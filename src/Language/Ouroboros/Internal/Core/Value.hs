{-# LANGUAGE DataKinds       #-}
{-# LANGUAGE GADTs           #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}

{-|
Description : The evaluator's values, with its monad, environment and store until the closures split them
Stability   : internal
-}
-- Expr is exported with its pattern synonyms, Record and Array, so that Expr (..) brings them
module Language.Ouroboros.Internal.Core.Value
    ( module Language.Ouroboros.Internal.Core.Value
    , Expr (Primitive, Record, Array, PrimitiveOp, FunctionClosure, TypeValue, EvalError)
    ) where

import           Control.Monad.Reader                    (Reader, ReaderT, runReaderT)
import           Control.Monad.State.Strict              (State, evalState)
import           Data.IntMap.Strict                      (IntMap)
import qualified Data.IntMap.Strict                      as IntMap
import qualified Data.Map.Strict                         as Map
import           Data.Set                                (Set)
import qualified Data.Set                                as Set
import           Data.Text                               (Text)
import qualified Data.Text                               as T
import           Language.Ouroboros.Internal.Core.Error  (OuroError)
import qualified Language.Ouroboros.Internal.Core.Json   as I
import qualified Language.Ouroboros.Internal.Core.Kinds  as JLD
import qualified Language.Ouroboros.Internal.Core.Module as M
import           Language.Ouroboros.Internal.Core.Names  (valueName)
import qualified Language.Ouroboros.Internal.Core.Tree   as S
import qualified Language.Ouroboros.Internal.Core.Type   as R
import           Lens.Micro                              ((^.))
import           Lens.Micro.TH                           (makeLenses)
import           Text.Megaparsec                         (SourcePos)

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
-- each the built-in implementing it (see 'Language.Ouroboros.Internal.Modules.Prim'); they are among its
-- exports, and its root frame is empty. A name it re-exports is among its exports too, with
-- the import it comes from and its name there. Its path is as it was imported, for messages.
data Imported = Imported
    { importedPath      :: Text
    , importedRoot      :: Env
    , importedExports   :: Set Text
    , importedNatives   :: Map.Map Text Text
    , importedReexports :: Map.Map Text (Imported, Text)
    , importedFixities  :: [M.Fixity]               -- the infix lines of the operators it defines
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

    -- A record or an array, whose values may still hold errors or program-only values. A record
    -- is its attribute pairs and nothing else, a context the ordinary key "@context"; an
    -- attribute pair is part of a record, never a value of its own. Each keeps the errors it
    -- holds, lazily, so they are found once however often it is checked: written and matched
    -- through Record and Array, which fill and ignore them (see 'errorsIn')
    RecordNode  :: [(Text, Expr)] -> [OuroError] -> Expr
    ArrayNode   :: [Expr]         -> [OuroError] -> Expr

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


-- A record, its errors those of its values, kept with it
pattern Record :: [(Text, Expr)] -> Expr
pattern Record pairs <- RecordNode pairs _
    where Record pairs = RecordNode pairs (concatMap (errorsIn . snd) pairs)

-- An array, its errors those of its elements, kept with it
pattern Array :: [Expr] -> Expr
pattern Array items <- ArrayNode items _
    where Array items = ArrayNode items (concatMap errorsIn items)

{-# COMPLETE Primitive, Record, Array, PrimitiveOp, FunctionClosure, TypeValue, EvalError #-}


-- The errors embedded anywhere in a value. Only error leaves count: a binding that
-- holds a Duration or a function is fine, as long as it never reaches the output. A record's
-- or an array's are kept with it, computed the first time they are asked from its parts' own,
-- so a value checked at every call, an array given to each of 2000 calls, is walked once: values
-- never change, so the answer kept is the answer.
errorsIn :: Expr -> [OuroError]
errorsIn = \case
    EvalError err      -> [err]
    RecordNode _ errs  -> errs
    ArrayNode  _ errs  -> errs
    _noErrors          -> []


instance Eq Expr where
    Primitive a == Primitive b = a == b

    -- A record's maplets in order, as an array's values: the same maplets in any order is record/eq-unordered
    Record a     == Record b     = a == b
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
    Record      kvs        -> showString "Record "    . showsPrec 11 kvs
    Array       arr        -> showString "Array "     . showsPrec 11 arr
    PrimitiveOp name _     -> showString "PrimitiveOp " . showsPrec 11 name . showString " <native_function>"

    FunctionClosure _ kind (name, _) args result bodies -> showString "FunctionClosure <env> " . showsPrec 11 kind . showChar ' ' . showsPrec 11 name . showChar ' ' . showsPrec 11 args . showChar ' ' . showsPrec 11 result . showChar ' ' . showsPrec 11 bodies

    TypeValue ty -> showString "TypeValue " . showsPrec 11 ty

    EvalError err -> showString "EvalError " . showsPrec 11 err


-- The elements of an array value. The empty array, (make array), is an array with no elements,
-- its one form; like JSON arrays, their elements can be of any type.
asArray :: Expr -> Maybe [Expr]
asArray = \case
    Array elements -> Just elements
    _notAnArray    -> Nothing


-- The attribute pairs of a record value. The empty record, (make record), is a record with no
-- pairs, its one form.
asRecord :: Expr -> Maybe [(Text, Expr)]
asRecord = \case
    Record pairs   -> Just pairs
    _notARecord    -> Nothing


-- Type collapses L.Expr into internal I.Expr: a value the gate (validateAST) has let through
-- is a primitive, a record or an array, all the way down
freeze :: Expr -> I.Expr 'JLD.Primitive
freeze = \case
          Primitive   p -> p
          Record    p   -> I.Record [ (k, freeze v) | (k, v) <- p ]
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
    | otherwise    = Just (T.unwords (valueName name : map shown params))
    where
    shown param
        | "%" `T.isPrefixOf` S.paramName param = "(...)"
        | otherwise                            = valueName (S.paramName param)


humanReadableType :: Expr -> Text
humanReadableType =
    \case
     Primitive   p      -> "a " <> describePrimitive p
     Array       elems  -> describeArray elems
     PrimitiveOp {}     -> "a built-in procedure"
     EvalError   _      -> "an Error"
     Record      _      -> "a Record"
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
     I.String    _    -> "Text"
     I.Number    _    -> "Number"
     I.Boolean   _    -> "Boolean"
     I.URI       _    -> "Uri"
     I.Date      _    -> "Date"
     I.Null           -> "Null value"
     I.BlankNode _    -> "BlankNode"
     I.Record    _    -> "Record"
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
