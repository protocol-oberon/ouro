{-# LANGUAGE DataKinds       #-}
{-# LANGUAGE GADTs           #-}
{-# LANGUAGE TemplateHaskell #-}

module Data.Ouro.Lisp.Eval.Types where

import           Control.Monad.Reader        (Reader, ReaderT, runReaderT)
import           Control.Monad.State.Strict  (State, evalState)
import           Data.IntMap.Strict          (IntMap)
import qualified Data.IntMap.Strict          as IntMap
import           Data.List                   (sortOn)
import qualified Data.Map.Strict             as Map
import           Data.Ouro.Error.Types       (OuroError)
import qualified Data.Ouro.Internal.Expr     as I
import qualified Data.Ouro.Internal.Kinds    as JLD
import qualified Data.Ouro.Lisp.Module.Types as M
import qualified Data.Ouro.Lisp.Surface      as S
import qualified Data.Ouro.Refinement.Type   as R
import           Data.Set                    (Set)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Lens.Micro                  ((^.))
import           Lens.Micro.TH               (makeLenses)
import           Text.Megaparsec             (SourcePos)

-- Env.
--
-- The lexical environment: a chain of frames, one for each record, let, call or case branch,
-- each with its names and a link to the frame around it. A name is looked up in the nearest
-- frame first, then outwards to the module's root frame (defaultEnv), which has none of its
-- own. Each name is bound to a promise in the store (see 'Store'), so a binding is evaluated
-- once, in the frame it was written in, and a function closes over the frame it is defined in.
data Env = Env
    { _localScope       :: Map.Map Text Binding
    , _parentEnv        :: Maybe Env
    , _functionRegistry :: FunctionRegistry   -- Functions defined in this frame only
    , _moduleImports    :: Map.Map Text Imported   -- The module's imports, by qualifier
    , _modulePrelude    :: Maybe Imported   -- The module whose names are in scope unimported, if any
    , _callStack        :: Set FunctionId   -- The functions currently being called
    , _acceptedCalls    :: Set SourcePos    -- The module's calls that may call a function being called
    , _signatureScope   :: Map.Map Text Binding   -- The parameters before an argument, as its type sees them
    , _signatureFrames  :: Maybe Env   -- Where an argument's signature is written, its other names read there
    }


-- A module as its importers see it: its own root frame, in which its functions close over
-- its own functions and imports, and the names it exports. A primitive module's names are
-- each the built-in implementing it (see 'Data.Ouro.Lisp.Module.Prim'); they are among its
-- exports, and its root frame is empty. A name it re-exports is among its exports too, with
-- the import it comes from and its name there. Its path is as it was imported, for messages.
data Imported = Imported
    { importedPath      :: Text
    , importedRoot      :: Env
    , importedExports   :: Set Text
    , importedNatives   :: Map.Map Text Text
    , importedReexports :: Map.Map Text (Imported, Text)
    }


-- The module that defines a name a module exports, and its name there: the module itself, or,
-- following its re-exports, the one the function is written in, whose own frame it closes over
definedIn :: Imported -> Text -> Maybe (Imported, Text)
definedIn imported name
    | Just (from, original) <- Map.lookup name (importedReexports imported) = definedIn from original
    | name `Set.member` importedExports imported                            = Just (imported, name)
    | otherwise                                                             = Nothing


-- A module's root frame: its functions, the modules it imports, by qualifier, and its prelude,
-- whose names are in scope unqualified; none for ouro/prim's modules and ouro/prelude itself.
defaultEnv :: Maybe Imported -> Map.Map Text Imported -> M.Module -> Env
defaultEnv prelude imported moduleEnv = Env
    { _localScope       = Map.empty
    , _parentEnv        = Nothing
    , _functionRegistry = (moduleEnv ^. M.functionRegistry)
    , _moduleImports    = imported
    , _modulePrelude    = prelude
    , _callStack        = Set.empty
    , _acceptedCalls    = moduleEnv ^. M.acceptedCalls
    , _signatureScope   = Map.empty
    , _signatureFrames  = Nothing
    }


-- A frame of nothing, without even a prelude
emptyEnv :: Env
emptyEnv = Env
    { _localScope       = Map.empty
    , _parentEnv        = Nothing
    , _functionRegistry = Map.empty
    , _moduleImports    = Map.empty
    , _modulePrelude    = Nothing
    , _callStack        = Set.empty
    , _acceptedCalls    = Set.empty
    , _signatureScope   = Map.empty
    , _signatureFrames  = Nothing
    }


-- Expr.
--
-- A value as the evaluator has it: what a JSON-LD document holds, and also what only a
-- program has (a function, a Duration) and the errors met on the way.
--
-- An error is a value too (EvalError), so evaluation goes on past one: the records and
-- arrays around it are built, and every error in a graph is collected and reported at once
-- (errorsIn). A graph without errors or program-only values is then frozen into the
-- document ('freeze').
data Expr where
    -- A leaf of the document
    Primitive   :: I.Expr 'JLD.Primitive -> Expr

    -- A record or an array, whose values may still hold errors or program-only values
    Record      :: I.Expr 'JLD.Meta -> [(Text, Expr)] -> Expr
    Attr        :: Text             -> Expr           -> Expr
    Array       :: [Expr]                             -> Expr

    -- A built-in, by its name in the primitive registry, so its signature can be found and a
    -- failure can name it
    PrimitiveOp :: Text -> NativeFunction -> Expr

    -- A function, closed over the frame it is defined in, with its kind, a procedure or a
    -- refinement, kept from its definition so that membership in procedure and refinement is
    -- decided on the value, and its signature: its parameters and the requirement on its
    -- result, if it has one
    FunctionClosure :: Env -> M.FunctionDeclaration -> FunctionId -> [S.Param] -> Maybe (SourcePos, R.Type) -> [S.Expr] -> Expr

    -- A type a refinement is given as its argument, (vector number 3)'s number: a refinement,
    -- as a defined one's closure is, its names those of where it was written. Never data.
    TypeValue   :: R.Type -> Expr

    -- An error, where the value would have been
    EvalError   :: OuroError -> Expr

-- Builtins only read the environment, so they never need the promise store
type NativeFunction = SourcePos -> [Expr] -> Reader Env Expr


-- EvalM.
--
-- The evaluator monad: the lexical environment is read, and the promise store is
-- threaded through evaluation. Each binding becomes a promise in the store (from
-- step 3 of the scoping redesign), so it is evaluated once, in the environment it
-- was written in, and re-entering a promise that is still being forced is a cycle.
type EvalM = ReaderT Env (State Store)

-- What an evaluation keeps as it goes: the promises allocated, keyed by address, and the
-- value of each function of no parameters that closes over its module alone, once it has
-- been named as a value (see 'Engine.constant'), so that such a constant is evaluated at
-- most once. Addresses are never reused, so the next free address is always one past the
-- highest.
data Store = Store
    { _promises  :: IntMap Promise
    , _constants :: Map.Map FunctionId Expr
    }

data Promise = Promise
    { _promiseEnv   :: Env          -- The environment the binding was written in
    , _promiseExpr  :: S.Expr       -- The binding's code
    , _promiseName  :: Text         -- For cycle and error messages
    , _promisePos   :: SourcePos
    , _promiseState :: PromiseState
    }

data PromiseState
    = Unforced
    | Forcing                       -- Being evaluated: reaching it again is a cycle
    | Forced Expr

-- What a name in a frame is bound to: a promise for a record attribute pair, let
-- binding, function argument or pattern variable
newtype Binding = Promised Addr

type Addr = Int

-- A function's identity: its name and where it is defined. Every anonymous fn is named
-- 'fn', so the recursion check compares both.
type FunctionId = (Text, SourcePos)

type FunctionRegistry = Map.Map Text M.SomeFunction


runEvalM :: Env -> EvalM a -> a
runEvalM env m = evalState (runReaderT m env) (Store IntMap.empty Map.empty)


-- The errors embedded anywhere in a value. Only error leaves count: a binding that
-- holds a Duration or a function is fine, as long as it never reaches the output.
errorsIn :: Expr -> [OuroError]
errorsIn = \case
    EvalError err -> [err]
    Record _ kvs  -> concatMap (errorsIn . snd) kvs
    Array  elems  -> concatMap errorsIn elems
    Attr   _ v    -> errorsIn v
    _noErrors     -> []


instance Eq Expr where
    Primitive a == Primitive b = a == b

    -- A record's attribute pairs in any order, as JSON-LD reads them
    Record a1 b1 == Record a2 b2 = a1 == a2 && sortOn fst b1 == sortOn fst b2
    Attr   k1 v1 == Attr   k2 v2 = k1 == k2 && v1 == v2
    Array  a     == Array  b     = a == b

    -- Eval only leaves
    PrimitiveOp _ _     == PrimitiveOp _ _     = False
    EvalError   a       == EvalError   b       = a  == b

    -- Function Macro
    FunctionClosure {} == FunctionClosure {} = False

    -- A type given as an argument, by the type as written
    TypeValue a == TypeValue b = a == b

    -- Catch-all for shape mismatches
    _ == _ = False

instance Show Expr where
  showsPrec d expr = showParen (d > 10) $ case expr of
    Primitive   p          -> showString "Primitive " . showsPrec 11 p
    Record      meta kvs   -> showString "Record "    . showsPrec 11 meta . showChar ' ' . showsPrec 11 kvs
    Attr        k    v     -> showString "Attr "      . showsPrec 11 k    . showChar ' ' . showsPrec 11 v
    Array       arr        -> showString "Array "     . showsPrec 11 arr
    PrimitiveOp name _     -> showString "PrimitiveOp " . showsPrec 11 name . showString " <native_function>"

    FunctionClosure _ kind (name, _) args result bodies -> showString "FunctionClosure <env> " . showsPrec 11 kind . showChar ' ' . showsPrec 11 name . showChar ' ' . showsPrec 11 args . showChar ' ' . showsPrec 11 result . showChar ' ' . showsPrec 11 bodies

    TypeValue ty -> showString "TypeValue " . showsPrec 11 ty

    EvalError err -> showString "EvalError " . showsPrec 11 err


-- The elements of an array value. An array literal and the empty array, (make array), are
-- both arrays; like JSON arrays, their elements can be of any type.
asArray :: Expr -> Maybe [Expr]
asArray = \case
    Array elements       -> Just elements
    Primitive I.EmptyArr -> Just []
    _notAnArray          -> Nothing


-- The attribute pairs of a record value. A record literal and the empty record, (make record),
-- are both records, the empty one with no pairs.
asRecord :: Expr -> Maybe [(Text, Expr)]
asRecord = \case
    Record _ pairs       -> Just pairs
    Primitive I.EmptyRec -> Just []
    _notARecord          -> Nothing


-- Type collapses L.Expr into internal I.Expr: a value the gate (validateAST) has let through
-- is a primitive, a record or an array, all the way down
freeze :: Expr -> I.Expr 'JLD.Primitive
freeze = \case
          Primitive   p -> p
          Record    m p -> I.Record m [ (k, freeze v) | (k, v) <- p ]
          Array       p -> I.Array (map freeze p)
          EvalError err -> error $ "Invariant: EvalError survived harvest: " ++ show err
          other         -> error $ "Invariant: Non-serializable node type: " ++ (T.unpack $ humanReadableType other)


-- How a function written where a value belongs is called, with its parameters' names,
-- (aat id label), or (artwork) for a function of none. A pattern parameter has no name, so
-- it is shown as (...). Nothing for a value, a built-in, whose parameters have no names, or
-- an anonymous fn, which has no name to call it by ('fn' is a special form, so no definition has it).
callOf :: Expr -> Maybe Text
callOf = \case
    FunctionClosure _ _ (name, _) params _ _ -> callTemplate name params
    _notAFunctionWithNames                 -> Nothing

callTemplate :: Text -> [S.Param] -> Maybe Text
callTemplate name params
    | name == "fn" = Nothing
    | otherwise    = Just ("(" <> T.unwords (name : map shown params) <> ")")
    where
    shown param
        | "%" `T.isPrefixOf` S.paramName param = "(...)"
        | otherwise                            = S.paramName param


humanReadableType :: Expr -> Text
humanReadableType =
    \case
     Primitive   p      -> "a " <> describePrimitive p
     Array       elems  -> describeArray elems
     PrimitiveOp {}     -> "a built-in procedure"
     EvalError   _      -> "an Error"
     Record      _ _    -> "a Record"
     Attr        _ _    -> "an unbound Attribute pair"
     FunctionClosure _ kind _ _ _ _
         -> case kind of
                M.Procedure  -> "a procedure"
                M.Refinement -> "a refinement"
     TypeValue   ty     -> "the type " <> R.renderType ty

-- Evaluates the root Array
describeArray :: [Expr] -> Text
describeArray =
    \case
     []    -> "an empty Array"
     elems@(x:_)
         | any ((/= humanReadableType x) . humanReadableType) elems
                 -> "an Array of mixed values"
         | otherwise
                 -> case x of
                        Array inner -> "an Array of "         <> describeInnerArray inner
                        _innerArray -> "an Array containing " <> humanReadableType x

-- Recursively pluralizes nested Arrays until it hits the payload
describeInnerArray :: [Expr] -> Text
describeInnerArray =
    \case
     []    -> "empty Arrays"
     (x:_) -> case x of
                  Array inner -> "Arrays of " <> describeInnerArray inner
                  _notNested  -> "Arrays containing " <> humanReadableType x

-- Helper to describe the inner Primitive
describePrimitive :: I.Expr 'JLD.Primitive -> Text
describePrimitive =
    \case
     I.String    _    -> "String"
     I.Number    _    -> "Number"
     I.Boolean   _    -> "Boolean"
     I.URI       _    -> "URI"
     I.Date      _    -> "Date"
     I.Null           -> "Null value"
     I.BlankNode _    -> "BlankNode"
     I.EmptyArr       -> "Empty Array"
     I.EmptyRec       -> "Empty Record"
     I.Record    _ _  -> "Record"
     I.Array     _    -> "Array"


-- Generated last: Env refers to 'Binding' and 'Expr'
makeLenses ''Env
makeLenses ''Promise
makeLenses ''Store


-- Traverses the entire environment scope chain to collect every active
-- bind handle currently available to the evaluator context.
allEnvKeys :: Env -> Set.Set Text
allEnvKeys env =
    let localKeys  = Map.keysSet (env ^. localScope)
        tmpltKeys  = Map.keysSet (env ^. functionRegistry)
        currentSet = Set.union localKeys tmpltKeys
    in case env ^. parentEnv of
           Nothing     -> currentSet
           Just parent -> Set.union currentSet (allEnvKeys parent)
