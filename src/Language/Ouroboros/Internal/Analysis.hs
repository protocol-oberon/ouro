{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs              #-}

{-|
Description : The static analysis: every module's names, calls and types judged as written, before anything runs
Stability   : internal
-}
-- The static analysis: every module checked as written, all of it, before anything is
-- evaluated, so a mistake in a function no graph calls, or in a branch not taken, is reported
-- too (see the org note, "Static analysis"). It checks names, that every name resolves where
-- it is written, and every refinement's name names a refinement; calls, that a call of a known
-- function has its arity; and recursion, that a function reaching itself by its name, or a
-- refinement by an assertion, goes down into a value each time round, so it finishes.
-- The scope rules are the evaluator's, and what a form is and what it binds come from
-- 'Analysis.Forms', which the evaluator uses too.
module Language.Ouroboros.Internal.Analysis
( analyseModule
) where

import           Control.Monad.Reader                           (ReaderT, runReaderT)
import qualified Control.Monad.Reader                           as Reader
import           Control.Monad.Trans                            (lift)
import qualified Control.Monad.Writer.CPS                       as CPS
import           Data.Containers.ListUtils                      (nubOrd)
import           Data.Foldable                                  (asum, toList)
import           Data.Function                                  ((&))
import           Data.Graph                                     (SCC (..), stronglyConnComp)
import           Data.List                                      (sortOn)
import qualified Data.Map.Strict                                as Map
import           Data.Maybe                                     (fromMaybe, isJust, mapMaybe)
import           Data.Monoid                                    (Ap (..))
import           Data.Sequence                                  (Seq)
import qualified Data.Sequence                                  as Seq
import qualified Data.Set                                       as Set
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Language.Ouroboros.Internal.Core.Error         (ErrorContext, OuroError (..))
import           Language.Ouroboros.Internal.Core.Module        (Declaration (..), FunctionKind (..),
                                                                 HigherExpression (..), Module, SomeFunction (..),
                                                                 exports, functionRegistry, graphRegistry,
                                                                 splitQualified)
import           Language.Ouroboros.Internal.Core.Names         (typeName, valueName)
import           Language.Ouroboros.Internal.Core.Signatures    (Signature (..), builtinArity, builtinSignatures)
import qualified Language.Ouroboros.Internal.Core.Tree          as S
import qualified Language.Ouroboros.Internal.Core.Type          as R
import qualified Language.Ouroboros.Internal.Core.Value         as L
import           Language.Ouroboros.Internal.Diagnostic.Message (closest, incorrectArity, lexicalError, notARefinement,
                                                                 notExported, notInPrelude, recursiveCall, refinementArity,
                                                                 unboundName, unknownRefinement, unknownQualifier, withBlurb)
import           Language.Ouroboros.Internal.Eval.Check         (singletonInBuiltIn)
import           Language.Ouroboros.Internal.Eval.Prelude       (defaultPrelude, kernelNames)
import           Language.Ouroboros.Internal.Modules.Bundled    (bundledPaths)
import           Language.Ouroboros.Internal.Syntax.Definitions (checkParams, functionBody, isFunctionKeyword)
import           Language.Ouroboros.Internal.Syntax.Forms       (BlockTarget (..), FrameEntry (..), bindableAttr,
                                                                 determineBlockTarget, hasValidOtherwise, holeName,
                                                                 isRestHole, isSubjectHole, letBindings, param,
                                                                 recordValues, shadowsForm)
import qualified Language.Ouroboros.Internal.Types.Lattice      as Lat
import           Lens.Micro                                     ((^.))
import           Text.Megaparsec                                (SourcePos)


-- A function that can be reached by its name: a function of the module, or a fn bound by name,
-- by a let binding or an attribute pair, where it is bound
data Node
    = Defn  Text
    | Bound Text SourcePos
    deriving (Eq, Ord)

nodeName :: Node -> Text
nodeName = \case
    Defn  name   -> name
    Bound name _ -> name

-- How a value relates to one of a function's parameters: no larger (the value itself, or
-- something no larger), or smaller, a part of it
data Rel = NoLarger | Smaller
    deriving (Eq, Ord)

-- What is known of a value's size: how it relates to each parameter of the function it is
-- written in, by the parameter's place. Nothing known is no entry.
type Size = Map.Map Int Rel

-- What a refinement's argument is, by its declared type: a refinement, <p ⊢ refinement>, which names
-- a type wherever one is written; or data, <n ⊢ number>, a value, written as a relation's argument
data Argument
    = TypeArg
    | ValueArg

-- The order in which a signature's types see its parameters: each the parameters before it, a
-- procedure's or a fn's; or a refinement's, its subject every argument, the type it is given
-- with them, and each argument the arguments before it
data Order
    = InOrder
    | SubjectFirst

-- A part of a value: smaller than whatever the value is no larger than
partOf :: Map.Map k Rel -> Map.Map k Rel
partOf = Map.map (const Smaller)

-- A value no larger than another
noLargerThan :: Size -> Size
noLargerThan = Map.map (const NoLarger)

-- A function's name written inside another function (or itself), where it is written: a call,
-- with the size of each argument, or the function named otherwise, its arguments unknown
data Call = Call
    { callFrom :: Node
    , callTo   :: Node
    , callPos  :: SourcePos
    , callArgs :: Maybe [Size]
    }

-- What the walk finds: errors, and the calls by name between functions, in the order found
data Found = Found (Seq OuroError) (Seq Call)

instance Semigroup Found where
    Found errs found <> Found errs' found' = Found (errs <> errs') (found <> found')

instance Monoid Found where
    mempty = Found Seq.empty Seq.empty


-- What a name can refer to where it is written: the names bound around it (attribute pairs,
-- let bindings, parameters, holes), each with the function it names, if it binds a fn; the
-- module's own functions; and the modules it imports, by qualifier. The built-ins come after
-- them all. The function being written, if any, is where a name of another function calls it,
-- and the names whose size is known are known against its parameters.
data Scope = Scope
    { scopeLocals    :: Map.Map Text (Maybe Node)
    , scopeFunctions :: L.FunctionRegistry
    , scopeImports   :: Map.Map Text L.Imported
    , scopePrelude   :: Maybe L.Imported
    , scopeOwner     :: Maybe Node
    , scopeSizes     :: Map.Map Text Size
    , scopeArguments :: Map.Map Text Argument
    , scopeKeys      :: Set.Set Text            -- The keys of the records around, which bind nothing
    }

-- Whether a binding around this point has the name: a local or a function of the module
bound :: Scope -> Text -> Bool
bound scope name = Map.member name (scopeLocals scope) || Map.member name (scopeFunctions scope)

-- The scope with more names bound around it, none of them a function's
within :: Set.Set Text -> Scope -> Scope
within more = withinFrame (Map.fromSet (const Nothing) more)

-- The scope with a frame's names bound around it, of no known size
withinFrame :: Map.Map Text (Maybe Node) -> Scope -> Scope
withinFrame more scope = scope { scopeLocals = more <> scopeLocals scope
                               , scopeSizes  = scopeSizes scope `Map.difference` more }

-- The scope with the sizes of some of its names known
sized :: Map.Map Text Size -> Scope -> Scope
sized sizes scope = scope { scopeSizes = Map.filter (not . Map.null) sizes <> scopeSizes scope }

-- The scope inside a function's body, where sizes are known against its parameters
inside :: Node -> Scope -> Scope
inside node scope = scope { scopeOwner = Just node, scopeSizes = Map.empty }

-- The function a name names, where it is written: one bound around it by name, or one of the
-- module; not a built-in, nor an import's, which cannot call back
named :: Scope -> Text -> Maybe Node
named scope name =
    case Map.lookup name (scopeLocals scope) of
        Just local -> local
        Nothing    -> case Map.member name (scopeFunctions scope) of
                          True  -> Just (Defn name)
                          False -> Nothing


-- The analysis's steps: reading the scope a part is written in, and reporting what is found,
-- which is never taken back. Only the definitions of 'Walk' below see inside it.
newtype Analysis a = Analysis (ReaderT Scope (CPS.Writer Found) a)
    deriving newtype (Functor, Applicative, Monad)

-- A walk: each part read in the scope it is written in, finding errors and the calls between
-- functions; one walk and another, each in turn, is a walk, and no walk is one too. A scope is
-- entered only by 'entering', so a part is never read in a scope it is not written in.
type Walk = Ap Analysis ()

-- What a walk finds, begun in a scope
runWalk :: Scope -> Walk -> Found
runWalk here (Ap (Analysis walk)) = CPS.execWriter (runReaderT walk here)

-- The scope a part is written in, read where it is
withScope :: (Scope -> Walk) -> Walk
withScope reading = Ap (Analysis Reader.ask >>= getAp . reading)

-- A part written in a scope inside this one
entering :: (Scope -> Scope) -> Walk -> Walk
entering inner (Ap (Analysis walk)) = Ap (Analysis (Reader.local inner walk))

report :: OuroError -> Walk
report err = Ap (Analysis (lift (CPS.tell (Found (Seq.singleton err) Seq.empty))))

recordCall :: Call -> Walk
recordCall call = Ap (Analysis (lift (CPS.tell (Found Seq.empty (Seq.singleton call)))))


-- Every error in a module's functions and graphs, in source order, with its prelude and the
-- modules it imports, by qualifier; and the calls by name found to go down into a value, by
-- where their function's name is written, which the evaluator lets call a function already
-- being called
analyseModule :: Maybe L.Imported -> Map.Map Text L.Imported -> Module -> ([OuroError], Set.Set SourcePos)
analyseModule prelude imported ouroModule =
    (sortOn errPos (nubOrd (toList errs <> circleErrors)), accepted)
    where
    (circleErrors, accepted) = recursion (toList found)

    Found errs found = runWalk root $
                           foldMap function (Map.elems (ouroModule ^. functionRegistry))
                        <> foldMap graph    (Map.elems (ouroModule ^. graphRegistry))
                        <> foldMap reexport (ouroModule ^. exports)

    root = Scope Map.empty (ouroModule ^. functionRegistry) imported prelude Nothing Map.empty Map.empty Set.empty

    -- A qualified export is an import's function, re-exported: its qualifier names an import
    -- (SCP0007) and its name one of that module's exports (SCP0008), reported at the export.
    -- An unqualified one is the module's own, which the parser checks.
    reexport :: (Text, SourcePos) -> Walk
    reexport (name, pos) =
        case splitQualified name of
            Just _  -> resolve pos name
            Nothing -> mempty

    -- A body the parser rejected is reported by the parser. The return type is read as an
    -- assertion on the body, which is how it is checked: a call of its refinement on the result.
    -- A refinement true by its signature has no body, so its parameters' types are all there is.
    -- Its parameters are arguments throughout its body, its result's type included.
    function :: SomeFunction -> Walk
    function (SomeFunction (Function kind pos name _ params resultType body)) =
        resultVariables params resultType
        <> case body of
               S.Form bodyPos []
                   -> entering itsOwn (parameters (orderOf kind) ownParameters params (S.Literal bodyPos (S.Bool True)))

               S.Form _ exprs | Right result <- functionBody name pos exprs
                   -> entering itsOwn (parameters (orderOf kind) ownParameters params (returned resultType result))

               _rejected
                   -> mempty
        where
        itsOwn around = (inside (Defn name) around) { scopeArguments = argumentsOf kind params }

    -- A type variable in the result's type that no parameter's type names puts the result in
    -- every refinement, which nothing is: it is refused there, as Lean refuses an implicit it
    -- cannot synthesise. A variable is a letter, alone or with Lean's suffixes, that names no
    -- parameter and no function of the module.
    resultVariables :: [S.Param] -> Maybe (SourcePos, R.Type) -> Walk
    resultVariables params = \case
        Just (tPos, result) -> withScope $ \here ->
            let variablesOf ty = [ v | v <- R.definedNames ty, R.isTypeVariable v
                                     , v `notElem` map S.paramName params, Map.notMember v (scopeFunctions here) ]
                given          = concat [ variablesOf ty | Just (_, ty) <- map S.paramType params ]
            in foldMap (report . OuroError tPos . resultOnlyVariable)
                       (nubOrd [ v | v <- variablesOf result, v `notElem` given ])
        Nothing             -> mempty

    returned resultType result = maybe result (\(tPos, ty) -> S.Asserted tPos ty result) resultType

    orderOf :: FunctionKind declared -> Order
    orderOf = \case
        RefinementKind -> SubjectFirst
        ProcedureKind  -> InOrder

    -- A function's arguments, as its body and its result's type see them: one typed refinement
    -- names a type, any other a value. A refinement's are every parameter after its subject, and
    -- its subject too when it is a refinement, which its body may ask as a type, <r ∈ r>, its
    -- signature never naming it; a procedure's are its parameters.
    argumentsOf :: FunctionKind declared -> [S.Param] -> Map.Map Text Argument
    argumentsOf kind params =
        case (kind, params) of
            (RefinementKind, subject : arguments)
                -> Map.fromList (  [ (S.paramName subject, TypeArg) | TypeArg <- [argumentKind subject] ]
                                <> [ (S.paramName argument, argumentKind argument) | argument <- arguments ] )

            (ProcedureKind, _)
                -> Map.fromList [ (S.paramName parameter, argumentKind parameter) | parameter <- params ]

            _noArguments
                -> Map.empty

    graph :: HigherExpression 'GraphExpr -> Walk
    graph (Graph _ _ body) = names body

-- Each parameter of a function, as its own body sees it: itself
ownParameters :: [Size]
ownParameters = [ Map.singleton i NoLarger | i <- [0 ..] ]


-- A function that reaches itself by its name, directly or through others, must go down into a
-- value each time round: Lee, Jones and Ben-Amram's size-change termination (2001). Each call
-- in a circle of functions relates the arguments it passes to the caller's parameters; the
-- circle finishes when every way round it, followed until it repeats itself, passes some
-- parameter a part of itself. One that might not finish is reported once, at the name that
-- closes it: the last written. The calls of the circles that finish are accepted, by where
-- they are written. A function reached through a value, a parameter, or a function a call
-- returns, is the evaluator's to check, when it is called.
recursion :: [Call] -> ([OuroError], Set.Set SourcePos)
recursion calls =
    ( [ OuroError (callPos closing) (recursiveCall (map nodeName (route next (callTo closing) (callFrom closing) <> [callTo closing])))
      | (False, within') <- circles
      , closing : _ <- [reverse (sortOn callPos within')]
      ]
    , Set.fromList [ callPos call | (True, within') <- circles, call <- within' ]
    )
    where
    circles = [ (finishes within', within')
              | CyclicSCC circle <- stronglyConnComp [ (node, node, Map.findWithDefault [] node next) | node <- Map.keys next ]
              , let members = Set.fromList circle
                    within' = [ call | call <- calls, callFrom call `Set.member` members, callTo call `Set.member` members ]
              ]

    next = Map.fromListWith (<>) ([ (callFrom call, [callTo call]) | call <- calls ] <> [ (callTo call, []) | call <- calls ])


-- How one call, or a run of calls, relates the parameters of the function it starts in to
-- those of the function it ends in: an arc from a parameter to one, when the argument passed
-- for it is known against the first
data Change = Change Node Node (Map.Map (Int, Int) Rel)
    deriving (Eq, Ord)

-- Whether every way round a circle of calls finishes: of the changes its runs of calls make,
-- each that starts and ends in one function and stays the same when run twice passes some
-- parameter a part of itself
finishes :: [Call] -> Bool
finishes calls = and [ descends arcs | change@(Change from to arcs) <- Set.toList (closure (Set.fromList (map changeOf calls)))
                                     , from == to
                                     , andThen change change == Just change ]
    where
    changeOf call = Change (callFrom call) (callTo call) $
                    Map.fromListWith max [ ((i, j), rel) | (j, argument) <- zip [0 ..] (fromMaybe [] (callArgs call))
                                                         , (i, rel) <- Map.toList argument ]

    descends arcs = or [ rel == Smaller | ((i, j), rel) <- Map.toList arcs, i == j ]

    -- Every run of calls, until no new change is made: finitely many, since a change is two
    -- functions and arcs between their parameters
    closure changes = case changes <> Set.fromList (mapMaybe (uncurry andThen) [ (a, b) | a <- Set.toList changes, b <- Set.toList changes ]) of
                          more | more == changes -> changes
                               | otherwise       -> closure more

-- One run of calls, then another that starts where it ends
andThen :: Change -> Change -> Maybe Change
andThen (Change from middle arcs) (Change middle' to arcs') =
    case middle == middle' of
        True  -> Just (Change from to (Map.fromListWith max [ ((i, k), max rel rel') | ((i, j), rel) <- Map.toList arcs
                                                                                     , ((j', k), rel') <- Map.toList arcs'
                                                                                     , j == j' ]))
        False -> Nothing


-- The functions from one to another, both included, following calls
route :: Map.Map Node [Node] -> Node -> Node -> [Node]
route next start goal = fromMaybe [start, goal] (search Set.empty start)
    where
    search seen node
        | node == goal             = Just [goal]
        | node `Set.member` seen   = Nothing
        | otherwise                = (node :) <$> asum (map (search (Set.insert node seen)) (Map.findWithDefault [] node next))


-- A function's parameters, and the holes of their patterns, are bound around its body, with
-- each parameter's size, as the function is called. The values in a pattern are read in the
-- scope the function is written in, which cannot see its parameters. A malformed pattern
-- stops the call before the body, so the body is not looked into. A parameter's refinement
-- is asserted on its argument, of the size the call gives it. Its type sees the parameters the
-- order gives it as arguments, and names no parameter it cannot see: itself, or one after it.
parameters :: Order -> [Size] -> [S.Param] -> S.Expr -> Walk
parameters order sizes params body =
    case mconcat <$> traverse pattern [ p | Just p <- map S.paramPattern params ] of
        Nothing                   -> mempty
        Just (patternWalk, holes) -> contracts <> patternWalk
                                  <> entering (sized given . within (Set.fromList (map S.paramName params) <> holes
                                                                     <> binders))
                                              (names body)
    where
    -- A parameter's type is asserted on its argument, so a refinement it names at a key or an
    -- element is called on a part of the argument: one named in its own subject's type goes down.
    -- A type naming a parameter it cannot see is that error alone, its names not looked into.
    contracts = mconcat
        [ case [ other | other <- nubOrd (R.definedNames ty), other `elem` unseen i ] of
              []      -> entering (seeing i) (typeNames tPos ty (Just [argument]))
              refused -> foldMap (\other -> report (OuroError tPos (unseenParameter (S.paramName parameter) other
                                                                       (other `elem` map S.paramName params))))
                                 refused
        | (i, parameter@(S.Param _ (Just (tPos, ty)) _), argument)
              <- zip3 [0 :: Int ..] params (sizes <> repeat Map.empty) ]

    -- The scope a parameter's type is read in: the parameters it sees, as arguments, in place of
    -- this signature's own, and any argument a function around it is given
    seeing i around =
        around { scopeArguments = Map.fromList (visible i)
                               <> Map.withoutKeys (scopeArguments around) (Set.fromList (concatMap namesOf params)) }

    visible i = case (order, i) of
        (SubjectFirst, 0) -> asArguments (drop 1 params)
        (SubjectFirst, _) -> asArguments (take (i - 1) (drop 1 params))
        (InOrder, _)      -> asArguments (take i params)

    -- The parameters a type may not name: itself, and those after it with their binders. A
    -- refinement's subject sees every argument, and its own name in its type is refused where
    -- the refinement is parsed.
    unseen i = case (order, drop i params) of
        (SubjectFirst, _) | i == 0 -> []
        (_, itself : after)        -> S.paramName itself : concatMap namesOf after
        (_, [])                    -> []

    -- Each parameter, as the types after it see it, and the parts of it its type binds, values
    asArguments = concatMap (\parameter -> (S.paramName parameter, argumentKind parameter)
                                           : [ (name, ValueArg) | name <- bindersOf parameter ])

    namesOf parameter = S.paramName parameter : bindersOf parameter

    bindersOf parameter = [ name | Just (_, ty) <- [S.paramType parameter], name <- R.binderNames ty ]

    -- The names a parameter's type binds, <r ⊢ (record <_label ↦ ?l>)>, each a part of the argument
    binders = Set.fromList (concatMap bindersOf params)

    given = Map.unions [ Map.insert (S.paramName p) argument (foldMap (`holeSizes` argument) (S.paramPattern p))
                         <> Map.fromList [ (name, partOf argument) | Just (_, ty) <- [S.paramType p], name <- R.binderNames ty ]
                       | (p, argument) <- zip params (sizes <> repeat Map.empty) ]


-- A case or parameter pattern, as 'matchPattern' reads it: the walk of the values it compares
-- by, and the names its holes bind; or Nothing when it is malformed, which is the evaluator's
-- error: a hole inside a value, a Record pattern with anything but ':key pattern' entries and
-- one '?..rest', or a '?..rest' before the end of an Array pattern. The walk is run only when
-- the whole pattern is well formed, so a malformed one reports nothing of its parts.
pattern :: S.Expr -> Maybe (Walk, Set.Set Text)
pattern = \case
    S.Hole _ hole
        -> Just (mempty, holeBinds hole)

    S.Form _ elems
        | any S.isAttrForm elems
        -> let keyed  = [ p | S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str _), p] <- elems ]
               rests  = [ hole | S.Hole _ hole <- elems, isRestHole hole ]
               strays = length elems - length keyed - length rests
           in case (strays, rests) of
                  (0, [])     -> mconcat <$> traverse pattern keyed
                  (0, [rest]) -> (<> (mempty, holeBinds rest)) . mconcat <$> traverse pattern keyed
                  _malformed  -> Nothing

    p@(S.Form _ (S.Symbol _ _ : _))
        -> byValue p

    S.Form _ elems
        | any isRestHole [ hole | S.Hole _ hole <- drop 1 (reverse elems) ]
        -> Nothing
        | otherwise
        -> mconcat <$> traverse pattern elems

    p   -> byValue p

    where
    holeBinds hole = foldMap Set.singleton (holeName hole)

    byValue p = case S.containsHole p of
                    True  -> Nothing
                    False -> Just (names p, Set.empty)


-- The sizes of the holes of a pattern matched against a value of a known size: a hole in it
-- is a part of the value, but for a hole that is the whole pattern, or a rest hole alone in
-- its pattern, which may be all of it
holeSizes :: S.Expr -> Size -> Map.Map Text Size
holeSizes p argument = Map.map (\case Smaller -> partOf argument; NoLarger -> argument) (parts p)
    where
    parts = \case
        S.Hole _ hole        -> named' NoLarger hole
        S.Asserted _ _ inner -> parts inner
        S.Form _ elems       -> Map.unions (map (element (length elems)) elems)
        _noHole              -> Map.empty

    element count = \case
        S.Hole _ hole
            | isRestHole hole, count == 1 -> named' NoLarger hole
            | otherwise                   -> named' Smaller hole
        S.Asserted _ _ inner              -> element count inner
        S.Form _ [S.Symbol _ "%attr", _, inner]
                                          -> partOf (parts inner)
        nested                            -> partOf (parts nested)

    named' rel hole = foldMap (`Map.singleton` rel) (holeName hole)


-- What is known of the size of an expression's value, against the parameters of the function
-- it is written in: a name of known size; a path into a value, a part of it; and get-or with
-- an empty fallback, image and filter, no larger than the value they look into
size :: Scope -> S.Expr -> Size
size scope = \case
    S.Symbol _ name        -> Map.findWithDefault Map.empty name (scopeSizes scope)
    S.Asserted _ _ inner   -> size scope inner
    S.Required _ _ _ inner -> size scope inner
    S.Form _ items
        | shadowsForm (bound scope) items                         -> Map.empty
    S.Form _ (S.Symbol _ "image" : target : _ : _)                -> noLargerThan (size scope target)
    S.Form _ [S.Symbol _ "filter", xs, _]                         -> noLargerThan (size scope xs)
    _unknown                                                      -> Map.empty

-- An element of an Array of known size is a part of it
elementSize :: Scope -> S.Expr -> Size
elementSize scope = partOf . size scope


-- Every name in an expression resolves where it is written
names :: S.Expr -> Walk
names = \case
    S.Symbol pos name            -> resolve pos name
    S.Asserted pos ty inner      -> asserted pos ty inner
    S.Required pos ty _ inner    -> asserted pos ty inner
    -- A type given as a value: its names resolved as a type's are, with no subject to size
    S.TypeValue pos ty           -> typeNames pos ty Nothing
    S.Form pos items             -> form pos items
    _leaf                        -> mempty
    where
    asserted pos ty inner = withScope (\here -> typeNames pos ty (Just [size here inner])) <> names inner


-- The refinements a type names, each resolved as 'refinementName' resolves one, however deep in
-- ∪ ∩ ∖ it is written. An array's element type is about its elements, and a record type's key
-- types about the values at its keys, each a part of the subject, so a refinement asserted on
-- them goes down into the value
typeNames :: SourcePos -> R.Type -> Maybe [Size] -> Walk
typeNames pos ty args = case ty of
    R.Named refinement -> refinementName pos refinement args
    R.Union a b        -> typeNames pos a args <> typeNames pos b args
    R.Inter a b        -> typeNames pos a args <> typeNames pos b args
    R.Minus a b        -> typeNames pos a args <> typeNames pos b args
    R.ArrayOf element  -> typeNames pos element (fmap (map partOf) args)
    R.RecordOf _ pairs -> foldMap (\(_, t) -> typeNames pos t (fmap (map partOf) args)) pairs
    R.At _ t           -> typeNames pos t (fmap (map partOf) args)
    R.Bind _ t         -> typeNames pos t args
    R.Is _             -> mempty
    R.Applied name ts  -> relationName pos name ts args
                       <> withScope (\here -> foldMap (\t -> typeNames pos t Nothing) (typesGiven here name ts))


-- What the lattice knows where a type is written: the built-ins, a value written checked as a
-- value is, and the domain each refinement of the module declares, given its arguments
latticeOf :: Scope -> Lat.Known
latticeOf scope = Lat.builtInsOnly
    { Lat.singletonIn    = singletonInBuiltIn
    , Lat.declaredDomain = \name given -> case Map.lookup name (scopeFunctions scope) of
          Just (SomeFunction (Function RefinementKind _ _ _ (S.Param _ (Just (_, ty)) _ : arguments) _ _))
              -> R.instantiate (map S.paramName arguments) ty given
          _notARefinement
              -> Nothing
    }


-- A type variable in a result's type that no parameter's type names
resultOnlyVariable :: Text -> ErrorContext
resultOnlyVariable variable =
    lexicalError ( "The result's type names the type variable '" <> variable <> "', which no parameter's type names, "
                <> "so it would put the result in every refinement." )
    & withBlurb ( "A variable says the result keeps what the arguments share: name it in a parameter's type too, "
               <> "(x : " <> variable <> "), or write the type the result has." )


-- A parameter's type naming the parameter, or one after it or a part one binds, which it cannot
-- see: the arguments are checked in order, each type knowing only the arguments before it
unseenParameter :: Text -> Text -> Bool -> ErrorContext
unseenParameter writtenParameter writtenOther isParameter =
    case (parameter == other, isParameter) of
        (True, _)
            -> lexicalError ("The type of the parameter '" <> parameter <> "' names it.")
               & withBlurb ( "A parameter's type says what its argument must be before the argument is known, "
                          <> "so it never names its own parameter." )

        (False, True)
            -> lexicalError ( "The type of the parameter '" <> parameter <> "' names '" <> other
                           <> "', a parameter after it." )
               & withBlurb ( "A type names only the parameters before it, as the arguments are checked in order: "
                          <> "write '" <> other <> "' before '" <> parameter <> "'." )

        (False, False)
            -> lexicalError ( "The type of the parameter '" <> parameter <> "' names '" <> other
                           <> "', which a parameter after it binds." )
               & withBlurb ( "A type names only the parameters before it, and the parts their types bind, as the "
                          <> "arguments are checked in order: write the parameter binding '" <> other <> "' before '"
                          <> parameter <> "'." )
    where
    (parameter, other) = (valueName writtenParameter, valueName writtenOther)


-- What a refinement's argument is, by its declared type: a refinement slot, <p ⊢ refinement>, or a
-- data slot, any other
argumentKind :: S.Param -> Argument
argumentKind argument =
    case S.paramType argument of
        Just (_, R.Named R.RRefinement) -> TypeArg
        _data                           -> ValueArg


-- The arguments of a relation or a refinement applied in a type that are types, whose names are
-- resolved: a refinement's in its refinement slots, when it is given as many as it takes; a
-- built-in relation's none, but size's, as it takes values, one that is not refused as no value
-- written ('relationIn'), and never read as a type too; any other's, every argument but a value
-- a refinement around it is given
typesGiven :: Scope -> Text -> [R.Type] -> [R.Type]
typesGiven scope name ts =
    case (Map.lookup name (scopeFunctions scope), Map.lookup name builtinSignatures) of
        (Just (SomeFunction (Function RefinementKind _ _ _ (_subject : arguments) _ _)), _)
            | length arguments == length ts
            -> [ t | (argument, t) <- zip arguments ts, TypeArg <- [argumentKind argument] ]

        (Nothing, Just (Signature _ _ _ _ (Just _)))
            | name /= "size"
            -> []

        _otherwise
            -> filter (not . namedValue scope) ts


-- A value written by its name where a relation takes a value: a name bound where the type is
-- written, an argument the function is given, <n ⊢ number>, (size n), a binding around it that
-- holds no fn, or a constant of the module, (gt cutoff). An argument comes first, so one given a
-- refinement is never a constant of its name; never an expression, which a let names.
namedValue :: Scope -> R.Type -> Bool
namedValue scope = \case
    R.Named (R.RDefined name)
        -> case (Map.lookup name (scopeArguments scope), Map.lookup name (scopeLocals scope)) of
               (Just ValueArg, _) -> True
               (Just TypeArg, _)  -> False
               (_, Just Nothing)  -> True
               (_, Just (Just _)) -> False
               (Nothing, Nothing) -> case Map.lookup name (scopeFunctions scope) of
                                         Just (SomeFunction (Function ProcedureKind _ _ _ [] _ _)) -> True
                                         _notAConstant                                            -> False
    _notAName
        -> False


-- A relation given all but its subject, (gt 1600), names a built-in relation, given the values
-- its other parameters take, each written; size's, a type of lengths. A refinement of the module,
-- (vector number 3), is given its arguments the same way, each by its slot, and is called on the
-- subject, of the size given; a procedure is not one; any other name is unknown, with the nearest
-- relation or refinement. A qualified name, number/gt, is not yet read.
relationName :: SourcePos -> Text -> [R.Type] -> Maybe [Size] -> Walk
relationName pos name args sizes = withScope (relationIn pos name args sizes)

relationIn :: SourcePos -> Text -> [R.Type] -> Maybe [Size] -> Scope -> Walk
relationIn pos name args sizes scope =
    case (Map.lookup name (scopeFunctions scope), Map.lookup name builtinSignatures) of
        (Just (SomeFunction (Function RefinementKind _ _ _ params _ _)), _)
            -> givenArguments (drop 1 params)

        (Just (SomeFunction (Function ProcedureKind _ _ _ _ _ _)), _)
            -> report (OuroError pos (notARefinement name))

        (Nothing, Just (Signature (_ : params) _ _ _ (Just _)))
            | length params /= length args
            -> report (OuroError pos (refinementArity name (length params) (length args)))
            | name /= "size", not (all written args)
            -> report (OuroError pos (lexicalError notAValue))
            | otherwise
            -> mempty

        (Nothing, Just _)
            -> report (OuroError pos (notARefinement name))

        (Nothing, Nothing)
            | "/" `T.isInfixOf` name -> mempty
            | otherwise              -> report (OuroError pos (unknownRefinement name (relations <> refinements)))
    where
    notAValue = "A relation's argument in a type is a value written: " <> typeName name <> " 1600." <> nearestArgument args

    -- A refinement given as many arguments as it takes: a refinement slot takes any type, which
    -- 'typesGiven' resolves, and a data slot a value. Its subject is of the size given, and its
    -- arguments of none known
    givenArguments arguments
        | length arguments /= length args
            = report (OuroError pos (refinementArity name (length arguments) (length args)))
        | (argument, given) : _ <- notValues
            = report (OuroError pos (lexicalError (notAValueFor argument <> nearestArgument [given])))
        | (argument, value, slot) : _ <- outsideSlots
            = report (OuroError pos (lexicalError (outsideSlotFor argument value slot)))
        | otherwise
            = naming (Defn name) pos (fmap (\subject -> take 1 subject <> (Map.empty <$ arguments)) sizes)
        where
        notValues = [ (argument, given) | (argument, given) <- zip arguments args
                                        , ValueArg <- [argumentKind argument], not (written given) ]

        -- A value written that the lattice finds outside its parameter's type, the arguments put
        -- in place in it: never in its slot, whenever the type is checked
        outsideSlots = [ (argument, value, slot)
                       | (argument, R.Is value) <- zip arguments args
                       , Just (_, declared) <- [S.paramType argument]
                       , let slot = fromMaybe declared (R.instantiate (map S.paramName arguments) declared args)
                       , Lat.member (latticeOf scope) value slot == Just False ]

    outsideSlotFor argument value slot =
        "The argument '" <> valueName (S.paramName argument) <> "' of the refinement '" <> typeName name <> "' is given "
        <> R.renderType (R.Is value) <> ", which is never in its type, " <> R.renderType slot <> "."

    notAValueFor argument =
        "The argument '" <> valueName (S.paramName argument) <> "' of the refinement '" <> typeName name <> "' is a value written: "
        <> "a literal, a constant, or one the refinement around it is given."

    -- A name that is none of the refinement's arguments: perhaps one of its values, misspelt
    nearestArgument given =
        case [ n | R.Named (R.RDefined n) <- given, Map.notMember n (scopeArguments scope) ] of
            misspelt : _
                -> closest misspelt [ a | (a, ValueArg) <- Map.toList (scopeArguments scope) ]
            _noneMisspelt
                -> ""

    -- A value written, or the name of one: an argument the refinement is given, or a constant
    -- A value written, a name bound to one, or a value computed from them, Gt (limit + 1): a
    -- built-in that is no relation applied to values written, as many deep as written
    written = \case
        R.Is _     -> True
        R.Applied f fargs
            | Just (Signature _ _ _ _ Nothing) <- Map.lookup f builtinSignatures
                   -> all written fargs
        -- A value asserted, Gt (3 :: Number), its singleton met with the type asserted
        R.Inter one other
            | written one || written other
                   -> True
        arg        -> namedValue scope arg

    relations   = [ n | (n, Signature _ _ _ _ (Just _)) <- Map.toList builtinSignatures ]
    refinements = [ n | SomeFunction (Function RefinementKind _ n _ _ _ _) <- Map.elems (scopeFunctions scope) ]


-- A refinement's name names a refinement of the module, titled. Unknown, it is SYN0000, with
-- the nearest refinement or built-in name; a function of the procedure kind is not one. An
-- assertion is a call of its refinement on the value it asserts, of the size given (unknown for
-- a signature's), so a refinement asserting itself must go down into a value too. An imported
-- refinement, people/titled, is not yet read, and a built-in refinement names nothing. A name
-- bound where the type is written comes first: an argument given a refinement is the type it is
-- given, naming no function of the module; a value, an argument given data, a binding holding
-- no fn or a constant, is its singleton, <m ⊢ n> asking that m is n. A name nothing binds and no
-- refinement has, a letter alone or with Lean's suffixes, a or a1, is a type variable,
-- read as value where it is checked.
refinementName :: SourcePos -> R.Refinement -> Maybe [Size] -> Walk
refinementName pos refinement args = case refinement of
    R.RDefined name
        -> withScope $ \here ->
           case (Map.lookup name (scopeArguments here), namedValue here (R.Named refinement)) of
               (Just TypeArg, _)
                   -> mempty
               (_, True)
                   -> mempty
               _notBound
                   -> case (Map.lookup name (scopeFunctions here), importedFunction here name) of
                          (Just (SomeFunction (Function RefinementKind _ _ _ _ _ _)), _)
                              -> naming (Defn name) pos args
                          (Just (SomeFunction (Function ProcedureKind _ _ _ _ _ _)), _)
                              -> report (OuroError pos (notARefinement name))
                          -- An import's, people/titled: a refinement it exports, asked where it
                          -- is defined; a procedure is none, and a name it does not give is the
                          -- qualified name's error, as a value's would be
                          (Nothing, Just (SomeFunction (Function RefinementKind _ _ _ _ _ _)))
                              -> mempty
                          (Nothing, Just (SomeFunction (Function ProcedureKind _ _ _ _ _ _)))
                              -> report (OuroError pos (notARefinement name))
                          (Nothing, Nothing)
                              | Just _ <- splitQualified name
                              -> resolve pos name
                              | R.isTypeVariable name
                              -> mempty
                              | otherwise
                              -> report (OuroError pos (unknownRefinement name (refinements here)))
    _builtIn
        -> mempty
    where
    refinements :: Scope -> [Text]
    refinements here = [ name | SomeFunction (Function RefinementKind _ name _ _ _ _)
                                    <- Map.elems (scopeFunctions here) ]


-- A name: one bound around it, a function of the module, or a built-in; or, qualified, a
-- function an import exports. Unbound, it is SCP0000, with the nearest name in scope, the
-- names Canon gives its own bindings ('%target', '%1') aside. A function's name, written in
-- a function but not called there, names it with arguments unknown.
resolve :: SourcePos -> Text -> Walk
resolve pos name = withScope (resolveIn pos name)

resolveIn :: SourcePos -> Text -> Scope -> Walk
resolveIn pos name scope
    | Just (qualifier, unqualified) <- splitQualified name
        = case Map.lookup qualifier (scopeImports scope) of
              Nothing
                  -> report (OuroError pos (unknownQualifier qualifier (Map.keys (scopeImports scope)) bundledPaths))
              Just imported
                  | unqualified `Set.member` exported -> mempty
                  | otherwise                         -> report (OuroError pos (notExported qualifier unqualified
                                                                                                 (Set.toList exported)))
                  where
                  exported = L.importedExports imported
    | bound scope name || inPrelude scope name
        = foldMap (\node -> naming node pos Nothing) (named scope name)
    | Just prelude <- L.importedPath <$> scopePrelude scope, prelude /= "ouro/prelude", Map.member name defaultPrelude
        = report (OuroError pos (notInPrelude name prelude))
    | otherwise
        = report (OuroError pos (unboundName name (Set.member name (scopeKeys scope))
                                             [ n | n <- inScope, not ("%" `T.isPrefixOf` n) ]))
    where
    inScope = Map.keys (scopeLocals scope) <> Map.keys (scopeFunctions scope)

-- A function named where it is written, from the function being written, if any
naming :: Node -> SourcePos -> Maybe [Size] -> Walk
naming node pos args = withScope $ \here ->
    case scopeOwner here of
        Just owner -> recordCall (Call owner node pos args)
        Nothing    -> mempty


-- A call: the function its head names, with the size of each argument, or its head read as
-- any other name
callForm :: [S.Expr] -> Walk
callForm items = withScope $ \here ->
    case items of
        S.Symbol pos name : args
            | Just node <- named here name -> naming node pos (Just (map (size here) args)) <> foldMap names args
        _notNamed                          -> foldMap names items

-- A function map, exists, forall, omits, filter or '->' calls with one argument of a known
-- size, and fold with two: one it names, or a fn written there, whose parameters are those
-- arguments
applied :: [Size] -> S.Expr -> Walk
applied arguments f = withScope $ \here ->
    case f of
        S.Symbol pos name
            | Just node <- named here name -> naming node pos (Just arguments)
        S.Form _ items
            | Just walk <- lambda here arguments items
                                           -> walk
        _otherValue                        -> names f

-- A fn, with the sizes of its parameters as it is called, as the scope given reads the form;
-- Nothing when the form is not one there. The walk it gives is read in that scope. Its parameters
-- are checked when it is written, and one the evaluator rejects is its error.
lambda :: Scope -> [Size] -> [S.Expr] -> Maybe Walk
lambda here sizes items = case items of
    _shadowed
        | shadowsForm (bound here) items                          -> Nothing
    [S.Symbol fnPos (S.formName -> "fn"), S.Form _ params, body]
        | Just typed <- traverse param (zip [1 ..] params)        -> Just (checked fnPos typed body)
    [S.Symbol fnPos (S.formName -> "fn"), S.Asserted tPos ty (S.Form _ params), body]
        | Just typed <- traverse param (zip [1 ..] params)
        -> Just (typeNames tPos ty Nothing <> checked fnPos typed body)
    S.Symbol _ (S.formName -> "fn") : _                           -> Just mempty
    _notAFn                                                       -> Nothing
    where
    checked fnPos typed body = case checkParams fnPos typed of
                                   Right () -> parameters InOrder sizes typed body
                                   Left _   -> mempty


-- A form, read as the evaluator reads it (see 'Engine.evalExpr'). A form the evaluator rejects
-- whole, without evaluating what is in it, is not looked into: its own error is the
-- evaluator's, where it is evaluated.
form :: SourcePos -> [S.Expr] -> Walk
form pos items = withScope $ \here -> case items of
    -- A special form's name that a binding around the form has is the binding's, as in Scheme:
    -- the form is an ordinary call of it
    _shadowed
        | shadowsForm (bound here) items              -> arity pos items <> callForm items

    S.Symbol _ "attr" : _                            -> mempty

    -- A path's keys are not names
    S.Symbol _ "has" : target : _ : _                -> names target
    S.Symbol _ "has" : _                             -> mempty
    S.Symbol _ "image" : target : _ : _              -> names target
    S.Symbol _ "image" : _                           -> mempty

    S.Symbol _ "array" : elements                    -> foldMap names elements
    S.Symbol _ "make" : S.Symbol _ "record" : rItems -> record rItems
    S.Symbol _ "make" : S.Symbol _ "array" : aItems  -> array aItems
    S.Symbol _ "make" : _                            -> mempty
    [S.Symbol _ "map", xs, f]                        -> refinementCalled pos items <> names xs <> applied [elementSize here xs] f
    S.Symbol _ "map" : _                             -> mempty
    [S.Symbol _ quantifier, xs, f]
        | quantifier `elem` quantifiers              -> refinementCalled pos items <> names xs <> applied [elementSize here xs] f
    S.Symbol _ quantifier : _
        | quantifier `elem` quantifiers              -> mempty
    -- The running value is of no size known here; each element is a part of the Array
    [S.Symbol _ "fold", xs, start, f]                -> refinementCalled pos items <> names xs <> names start
                                                     <> applied [Map.empty, elementSize here xs] f
    S.Symbol _ "fold" : _                            -> mempty
    [S.Symbol _ connective, xs]
        | connective `elem` ["all", "any"]           -> names xs
    S.Symbol _ connective : _
        | connective `elem` ["all", "any", "and", "or"] -> mempty
    [S.Symbol _ "%apply", f, x]                      -> applied [size here x] f <> names x
    [S.Symbol _ "->"]                                -> mempty
    [S.Symbol _ "with"]                              -> mempty

    S.Symbol _ (S.formName -> "let") : [S.Form _ bindings, body]
        | Right entries <- letBindings bindings      -> frame entries <> entering (framing entries) (names body)
    S.Symbol _ (S.formName -> "let") : _             -> mempty

    S.Symbol _ "when" : _                            -> mempty
    [S.Symbol _ (S.asks -> True), subject, S.Asserted tPos ty (S.Hole _ "%subject")]
        | not (isSubjectHole subject)                -> typeNames tPos ty (Just [size here subject]) <> names subject
    -- (∈ p) on its own asks the target of a case, so it is a case branch's head, which 'branch'
    -- reads; anywhere else there is no value for it to ask about. The old satisfies has a
    -- message of its own, naming what replaces it.
    [S.Symbol _ (S.formName -> "in"), S.Asserted _ _ (S.Hole _ "%subject")]
        -> lexicalError "(∈ p) on its own asks the target of a case, so it is written only as the head of a case branch."
           & withBlurb "Elsewhere, ask it of a value: (∈ x p), or <x ∈ p>."
           & OuroError pos
           & report
    S.Symbol _ (S.formName -> "satisfies") : _       -> mempty
    S.Symbol _ "assert" : _                          -> mempty
    S.Symbol _ "in" : _                              -> mempty
    S.Symbol _ keyword : _
        | isFunctionKeyword keyword                  -> mempty
    [S.Symbol _ "%binder", S.Literal _ (S.Str _)]    -> mempty

    S.Symbol _ (S.formName -> "fn") : _              -> fromMaybe mempty (lambda here [] items)

    [S.Symbol _ "%attr", S.Literal _ (S.Str _), value]
                                                     -> names value

    S.Symbol _ (S.formName -> "case") : target : branches
        | hasValidOtherwise branches                 -> names target <> foldMap (branch (size here target)) branches
        | otherwise                                  -> mempty

    S.Symbol _ "nth" : _                             -> mempty
    [S.Symbol _ op, coll, i, x]
        | op `elem` ["insert", "replace-at"]         -> foldMap names [coll, i, x]

    -- Anything else is what its elements make it. A call's head is a name like any other.
    _otherForm -> case determineBlockTarget items of
                      TargetRecord      -> record items
                      TargetList        -> array items
                      TargetFunctionApp -> refinementCalled pos items <> arity pos items <> callForm items

    where
    quantifiers = ["exists", "forall", "omits", "filter"]


-- A call of a known function has as many arguments as the function has parameters (SCP0002),
-- reported at the call with how the function is called, as the evaluator reports it, and a
-- call of a built-in as many as it takes (its arity in the prelude). Only a call written with the
-- function's name is known here: a function reached through a value, a parameter, a let
-- binding or map, is checked when it is called. So is a constant given arguments whose value
-- may be a function, a fn or a name, its value the function called; one whose value is plainly
-- none, a literal, a record or an array, is refused here.
arity :: SourcePos -> [S.Expr] -> Walk
arity pos items = withScope $ \here -> case items of
    S.Symbol _ name : args
        | Just (called, params) <- known here name
        , not (null params && not (null args) && mayBeFunction here name)
        , length params /= length args
        -> OuroError pos (miscounted here name called params args) & report
    -- A built-in, unless a binding around the call or a function of the module has its name,
    -- takes the number of arguments it is listed with, as the evaluator would report; so does
    -- a primitive, an import's name for a built-in
    S.Symbol _ name : args
        | Nothing <- known here name
        , not (bound here name)
        , Just (expected, hint) <- builtinNamed here name >>= (`Map.lookup` builtinArity)
        , expected /= length args
        -> incorrectArity name expected (length args)
           & withBlurb hint
           & OuroError pos
           & report
    _otherCall
        -> mempty


-- Whether the module's prelude, or the compiler beside it, puts a name in scope
inPrelude :: Scope -> Text -> Bool
inPrelude scope name = isJust (fromPrelude scope name) || name `elem` kernelNames

-- The module that defines a name the module's prelude puts in scope, and its name there
fromPrelude :: Scope -> Text -> Maybe (L.Imported, Text)
fromPrelude scope name = scopePrelude scope >>= (`L.definedIn` name)


-- The built-in a name at the head of a call names: the primitive the prelude puts in scope by
-- it, or one the compiler does; or, qualified, the built-in implementing the primitive an
-- import names, through any re-exports, number/gt being gt
builtinNamed :: Scope -> Text -> Maybe Text
builtinNamed scope name =
    case splitQualified name of
        Just (qualifier, unqualified)
            -> Map.lookup qualifier (scopeImports scope) >>= (`L.definedIn` unqualified) >>= native
        Nothing
            -> case fromPrelude scope name of
                   Just found                       -> native found
                   Nothing | name `elem` kernelNames -> Just name
                           | otherwise              -> Nothing
    where
    native (home, original) = Map.lookup original (L.importedNatives home)


-- The function a name at the head of a call names, by its own name, with its parameters: one
-- of the module, unless a binding around the call has the name, or one an import exports, or
-- one written in Ouro that the prelude puts in scope
-- Whether a constant of the module may have a function for its value: any but one whose body
-- ends in a literal, a record or an array. An import's is taken to, its body not read here.
mayBeFunction :: Scope -> Text -> Bool
mayBeFunction scope name =
    case Map.lookup name (scopeFunctions scope) of
        Just (SomeFunction (Function _ _ _ _ _ _ (S.Form _ body))) | value : _ <- reverse body
            -> not (plainValue value)
        _otherwise
            -> True
    where
    plainValue = \case
        S.Literal _ _                    -> True
        S.Form _ (S.Symbol _ "make" : _) -> True
        S.Form _ parts                   -> any S.isAttrForm parts
        _other                           -> False

known :: Scope -> Text -> Maybe (Text, [S.Param])
known scope name =
    case splitQualified name of
        Just (qualifier, unqualified)
            -> Map.lookup qualifier (scopeImports scope) >>= (`L.definedIn` unqualified) >>= \(home, original) ->
                   (unqualified,) <$> parametersOf (L.importedRoot home ^. L.functionRegistry) original
        Nothing
            -> case (Map.member name (scopeLocals scope), parametersOf (scopeFunctions scope) name) of
                   (True, _)           -> Nothing
                   (False, Just params) -> Just (name, params)
                   (False, Nothing)     -> fromPrelude scope name >>= \(home, original) ->
                                               (name,) <$> parametersOf (L.importedRoot home ^. L.functionRegistry) original

-- A call with the wrong number of arguments: a refinement named as a type and counted as a type
-- gives it its arguments, its subject not among them, a procedure as it is called
miscounted :: Scope -> Text -> Text -> [S.Param] -> [S.Expr] -> ErrorContext
miscounted here name called params args = case isRefinementNamed here name of
    True  -> refinementArity called (length params - 1) (length args - 1)
    False -> incorrectArity called (length params) (length args)
             & maybe id (\template -> withBlurb ("It is called " <> template <> ".")) (L.callTemplate called params)

-- Whether a name is a refinement of the module, asked as a call of it on its subject
isRefinementNamed :: Scope -> Text -> Bool
isRefinementNamed scope name = case Map.lookup name (scopeFunctions scope) of
    Just (SomeFunction (Function RefinementKind _ _ _ _ _ _)) -> True
    _notARefinement                                          -> False

parametersOf :: L.FunctionRegistry -> Text -> Maybe [S.Param]
parametersOf registry called = Map.lookup called registry >>= \case
    SomeFunction (Function _ _ _ _ params _ _) -> Just params

-- The function a qualified name names, people/titled, as its import gives it
importedFunction :: Scope -> Text -> Maybe SomeFunction
importedFunction scope name = do
    (qualifier, unqualified) <- splitQualified name
    (home, original)         <- Map.lookup qualifier (scopeImports scope) >>= (`L.definedIn` unqualified)
    Map.lookup original (L.importedRoot home ^. L.functionRegistry)

-- Whether a name names a refinement: an argument typed refinement, (p : Refinement), or, no
-- binding around it of the name, the module's or an import's, as 'known' finds a function
namesRefinement :: Scope -> Text -> Bool
namesRefinement scope name =
    case splitQualified name of
        Just _
            -> isRefinement (importedFunction scope name)
        Nothing
            | Just TypeArg <- Map.lookup name (scopeArguments scope) -> True
            | otherwise -> not (Map.member name (scopeLocals scope)) && isRefinement (Map.lookup name (scopeFunctions scope))
    where
    isRefinement = \case
        Just (SomeFunction (Function RefinementKind _ _ _ _ _ _)) -> True
        _otherwise                                              -> False

-- A refinement is a set, never called: (titled x) is refused, asked instead, x ∈ Titled; and so
-- is one given where a function is called, forall xs titled, asked by a fn or asks instead
refinementCalled :: SourcePos -> [S.Expr] -> Walk
refinementCalled pos items = withScope $ \here -> case items of
    S.Symbol _ name : subject : given
        | namesRefinement here name
        -> report (OuroError pos (refinementCalledError (namesRefinement here) name subject given))
    S.Symbol _ op : arguments
        | Just (S.Symbol fPos f) <- calledArgument op arguments, namesRefinement here f
        -> report (OuroError fPos (refinementGivenError f))
    _otherCall
        -> mempty
    where
    calledArgument op arguments = case (op, arguments) of
        (_, _ : f : _) | op `elem` ["forall", "exists", "filter", "map", "omits"] -> Just f
        ("fold", _ : _ : f : _)                                                     -> Just f
        _noFunction                                                                 -> Nothing

-- (titled x) refused, with the question it means as ML writes it, x ∈ Titled, or with arguments
-- x ∈ Vector Number 3; a value computed is written x. An argument naming a refinement, which
-- the scope says, is written as a type is
refinementCalledError :: (Text -> Bool) -> Text -> S.Expr -> [S.Expr] -> ErrorContext
refinementCalledError isRefinement name subject given =
    lexicalError ("'" <> typeName name <> "' is a refinement, a set of values, and never called.")
    & withBlurb ( "A refinement is asked of a value, never called on it. Perhaps ask it: "
               <> valueText subject <> " ∈ " <> typeName name <> foldMap ((" " <>) . argumentText) given <> "." )
    where
    valueText = \case
        S.Symbol _ n          -> valueName n
        S.Literal _ (S.Str s) -> R.renderType (R.Is (R.IsText s))
        S.Literal _ (S.Num n) -> R.renderType (R.Is (R.IsNumber n))
        _computed             -> "x"

    -- A type's name for a refinement, built-in or the scope's, a value's for any other name
    argumentText = \case
        S.Symbol _ n | R.refinementNamed n /= R.RDefined n || isRefinement n -> typeName n
        other                                                                -> valueText other

-- (forall xs titled) refused: the refinement is no function to give where one is called
refinementGivenError :: Text -> ErrorContext
refinementGivenError name =
    lexicalError ("'" <> typeName name <> "' is a refinement, a set of values, and never called, so it is no function to give here.")
    & withBlurb ("Perhaps give the question it asks of each value: fn x => x ∈ " <> typeName name <> ".")


-- A case branch: its condition, or its pattern's values, and its result, around which the
-- pattern's holes are bound, each a part of the target, of the size given
branch :: Size -> S.Expr -> Walk
branch target = \case
    S.Form _ [S.Symbol _ "otherwise", body]                   -> names body
    S.Form _ [S.Form _ [S.Symbol _ "%when", condition], body] -> names condition
                                                              <> entering (asked condition) (names body)
    S.Form _ [p, body]
        | S.isPatternForm p
        -> case pattern p of
               Just (patternWalk, holes) -> patternWalk
                                         <> entering (sized (holeSizes p target) . within holes) (names body)
               Nothing                   -> mempty
    S.Form _ [S.Literal _ _, body]                            -> names body
    _rejected                                                 -> mempty

    where
    -- A branch asking a refinement, ((∈ <_label ↦ ?l>) l): its binders are bound around its
    -- body, each a part of the target
    asked = \case
        S.Form _ [S.Symbol _ (S.asks -> True), _subject, S.Asserted _ ty _]
            -> let binders = R.binderNames ty
               in sized (Map.fromList [ (name, partOf target) | name <- binders ]) . within (Set.fromList binders)
        _condition
            -> id


-- A record's attribute pairs are data: each value is read in the scope around the record, never
-- naming a sibling, and its inlays too; an inlay of an array literal is the evaluator's error.
-- Its keys bind nothing, but are known inside it, so a name that is one is refused saying so.
record :: [S.Expr] -> Walk
record items = case recordValues items of
    Left _rejected -> mempty
    Right values   -> entering withKeys (foldMap names values)
                   <> withScope (\here ->
                          mconcat [ names e | S.Form _ inlay@[S.Symbol _ "%inlay", e] <- items
                                            , not (shadowsForm (bound here) inlay), not (literal TargetList e) ])
    where
    withKeys scope = scope { scopeKeys = scopeKeys scope <> Set.fromList [ key | Just (key, _, _) <- map bindableAttr items ] }


-- An array's elements; an attribute pair in it is erased, and an inlay of a record literal
-- is the evaluator's error
array :: [S.Expr] -> Walk
array items = withScope $ \here -> flip foldMap items $ \case
    S.Form _ (S.Symbol _ keyword : _)
        | isFunctionKeyword keyword                          -> mempty
    S.Form _ [S.Symbol _ "%binder", S.Literal _ (S.Str _)]   -> mempty
    S.Form _ (S.Symbol _ "attr" : _)                         -> mempty
    S.Form _ [S.Symbol _ "%attr", _, _]                      -> mempty
    S.Form _ inlay@[S.Symbol _ "%inlay", e]
        | not (shadowsForm (bound here) inlay), literal TargetRecord e
                                                             -> mempty
        | not (shadowsForm (bound here) inlay)               -> names e
    element                                                  -> names element


-- The values of a frame's bindings, a record's attribute pairs or a let's bindings, each read
-- with the frame's names but its own, which names what it names around the frame. A name
-- bound twice is bound to its first binding, so only the first is hidden from itself. A
-- binding of a fn is a function of its own, whose parameters are its own.
frame :: [FrameEntry] -> Walk
frame entries = withScope $ \here ->
    mconcat [ value here (withinFrame (visible i entry)) entry | (i, entry) <- zip [0 :: Int ..] entries ]
    where
    bindings = frameNames entries

    visible i entry = case entryKey entry `elem` map entryKey (take i entries) of
                          True  -> bindings
                          False -> Map.delete (entryKey entry) bindings

    -- A fn is told from any other value in the scope it is read in, then read there
    value here seen entry =
        case (Map.findWithDefault Nothing (entryKey entry) bindings, entryExpr entry) of
            (Just node, S.Form _ items)
                | Just walk <- lambda (inside node (seen here)) ownParameters items
                -> entering (inside node . seen) walk
            _otherValue
                -> entering seen (names (entryExpr entry))

-- The scope inside a frame: its names bound, each of the size its binding gives it
framing :: [FrameEntry] -> Scope -> Scope
framing entries around = sized (frameSizes around entries) (withinFrame (frameNames entries) around)

-- A frame's names, each bound to its first binding, with the function it names if that
-- binding is a fn
frameNames :: [FrameEntry] -> Map.Map Text (Maybe Node)
frameNames entries = Map.fromListWith (\_later first -> first) [ (entryKey entry, fnNode entry) | entry <- entries ]
    where
    fnNode entry = case entryExpr entry of
                       S.Form _ (S.Symbol _ (S.formName -> "fn") : _) -> Just (Bound (entryKey entry) (entryPos entry))
                       _notAFn                                        -> Nothing

-- The sizes of a frame's bindings, known against the function they are written in, each bound
-- to its first binding. A name the frame binds is of no known size in them, whether it names
-- a sibling or, in its own binding, the name around the frame.
frameSizes :: Scope -> [FrameEntry] -> Map.Map Text Size
frameSizes scope entries = Map.fromListWith (\_later first -> first) [ (entryKey entry, size framed (entryExpr entry)) | entry <- entries ]
    where
    framed = withinFrame (frameNames entries) scope


-- Whether an expression is a form its elements make a record or an array
literal :: BlockTarget -> S.Expr -> Bool
literal target = \case
    S.Form _ inner -> determineBlockTarget inner == target
    _notAForm      -> False
