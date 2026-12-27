{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

{-|
Description : The linter: warnings, and type errors appraised from compiled source
Stability   : internal
-}
module Language.Ouroboros.Internal.Analysis.Lint where

import           Control.Monad.Reader                           (runReader)
import           Data.Char                                      (isDigit, isLower, isUpper, toLower)
import           Data.Containers.ListUtils                      (nubOrd)
import           Data.List                                      (find)
import qualified Data.Map.Strict                                as Map
import           Data.Maybe                                     (isJust)
import qualified Data.Set                                       as Set
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Language.Ouroboros.Internal.Canon.Guards       (guardOperators)
import           Language.Ouroboros.Internal.Core.Error         (OuroError (..), OuroWarning (..))
import qualified Language.Ouroboros.Internal.Core.Json          as I
import qualified Language.Ouroboros.Internal.Core.Module        as M
import           Language.Ouroboros.Internal.Core.Names         (typeName, valueName)
import           Language.Ouroboros.Internal.Core.Signatures    (Signature (..), builtinSignatures, relationRule)
import qualified Language.Ouroboros.Internal.Core.Tree          as S
import qualified Language.Ouroboros.Internal.Core.Type          as R
import qualified Language.Ouroboros.Internal.Core.Value         as L
import           Language.Ouroboros.Internal.Diagnostic.Message (bodyIsAType, bodyOfTrue, booleanInSignature,
                                                                 branchOutside, conservesNothing, crossingHeads,
                                                                 deprecatedSyntax, emptyRecordType, emptyType,
                                                                 emptyTypeRequired, notSnakeCase, unreachableBranch,
                                                                 unstatedResult, parenthesisedResult,
                                                                 refinementNamedAsVariable, refinementOverValue,
                                                                 shadowedBuiltin, shadowedByWhere,
                                                                 undocumentedRefinement)
import           Language.Ouroboros.Internal.Eval.Builtins      (primitiveRegistry)
import           Language.Ouroboros.Internal.Eval.Check         (singletonInBuiltIn, singletonValue)
import           Language.Ouroboros.Internal.Eval.Prelude       (kernelNames)
import           Language.Ouroboros.Internal.Syntax.Definitions (specialForms)
import qualified Language.Ouroboros.Internal.Types.Lattice      as Lat
import           Lens.Micro                                     ((^.))
import           Text.Megaparsec                                (SourcePos, initialPos)


-- What the linter finds: a warning, or a type error decided from what is written alone, read in
-- the same walk, which the compile reports with the analysis's errors
type Finding = Either OuroError OuroWarning


-- lintModule.
--
-- Checks the parsed functions and graphs, each as a whole and then each expression in it, read
-- before Canon, as written.
lintModule :: M.Module -> [Finding]
lintModule ouroModule =
       concatMap (lintFunction known refinements results)  (Map.elems (ouroModule ^. M.functionRegistry))
    <> map Right (concatMap (lintVariables (Map.keysSet (ouroModule ^. M.functionRegistry)))
                            (Map.elems (ouroModule ^. M.functionRegistry)))
    <> concatMap (lintGraph known refinements results)    (Map.elems (ouroModule ^. M.graphRegistry))
    where
    known = knownOf ouroModule

    -- The module's refinements, which are asked and never called
    refinements = Set.fromList [ name | M.SomeFunction (M.Function M.RefinementKind _ name _ _ _ _)
                                            <- Map.elems (ouroModule ^. M.functionRegistry) ]

    -- The results the module's functions declare, a refinement's boolean among them
    results = Map.fromList [ (name, ty)
                           | M.SomeFunction (M.Function _ _ name _ _ (Just (_, ty)) _)
                                 <- Map.elems (ouroModule ^. M.functionRegistry) ]


-- What is declared of the values a case may ask of: the parameters around it, by name, with
-- their types, and the results the module's functions declare, a call's own
data Declared = Declared
    { declaredParams  :: Map.Map Text R.Type
    , declaredResults :: Map.Map Text R.Type
    , declaredContext :: Maybe R.Type   -- the type the expression's value goes into, a function's result
    , declaredRefinements :: Set.Set Text   -- the refinements in scope, asked and never called
    }


-- A function: named after a built-in or a special form, it replaces it, which is allowed, as
-- in Scheme, but worth saying; named in snake_case; a record pattern among its parameters; each
-- expression of its body. Its result is one expression, and parentheses around a single plain
-- value make it an array, (fn () ("hello")) returning ["hello"], which is rarely what was
-- meant, unless a return type says what is meant. A refinement has a doc, the rule a value that
-- fails it is reported with, and a body that adds to its signature.
lintFunction :: Lat.Known -> Set.Set Text -> Map.Map Text R.Type -> M.SomeFunction -> [Finding]
lintFunction known refinements results f@(M.SomeFunction (M.Function kind pos name doc params resultType written)) =
       map Right ( shadowing <> named (kindName f) pos name
                <> concatMap recordParameter [ p | S.Param _ _ (Just p) <- params ] )
    <> concatMap (lintExpression known declared) body
    <> map Right (result <> refinement)
    where
    -- The parser keeps a body as a form of its expressions, none for a refinement without one
    body = case written of
        S.Form _ exprs -> exprs
        _notAForm      -> []

    -- What the body is read against: its parameters' types, the module's results, its own result's
    -- type, and the refinements it may not call, a parameter declared one among them
    declared = Declared (typedParameters params body) results (snd <$> resultType)
                        (refinements <> Set.fromList [ p | S.Param p (Just (_, R.Named R.RRefinement)) _ <- params ])

    shadowing = case name `elem` specialForms || name `elem` kernelNames of
        True  -> [OuroWarning pos (shadowedBuiltin (kindName f) name Nothing)]
        False -> []

    result = case (resultType, body) of
        (Nothing, [expr]) -> lintResult name expr
        _typedOrNone      -> []

    refinement = case (kind, params, body) of
        (M.RefinementKind, [S.Param subject (Just (_, domain)) Nothing], [expr])
            -> undocumented <> asVariable <> lintBody known name subject domain expr
        (M.RefinementKind, _, _)
            -> undocumented <> asVariable
        _procedure
            -> []

    -- A refinement named as a type variable is, a or a1: never one in this module
    asVariable = case R.isTypeVariable name of
        True  -> [OuroWarning pos (refinementNamedAsVariable name)]
        False -> []

    undocumented = case doc of
        Nothing -> [OuroWarning pos (undocumentedRefinement name)]
        Just _  -> []


-- A type variable a function's parameters' types name and its result's does not: it conserves
-- nothing, and says no more than value would. A variable is a single letter or a word between
-- tildes that names no parameter and no function of the module; a result written as nothing
-- names none, a refinement's among them.
lintVariables :: Set.Set Text -> M.SomeFunction -> [OuroWarning]
lintVariables functions (M.SomeFunction (M.Function _ pos name _ params resultType _)) =
    [ OuroWarning pos (conservesNothing variable name)
    | variable <- nubOrd (concatMap variablesOf [ ty | Just (_, ty) <- map S.paramType params ])
    , variable `notElem` concatMap variablesOf (snd <$> maybe [] pure resultType) ]
    where
    variablesOf ty = [ v | v <- R.definedNames ty, R.isTypeVariable v
                         , v `notElem` map S.paramName params, v `Set.notMember` functions ]


-- A document: named in snake_case, and its expression
lintGraph :: Lat.Known -> Set.Set Text -> Map.Map Text R.Type -> M.HigherExpression 'M.GraphExpr -> [Finding]
lintGraph known refinements results (M.Graph pos name expr) =
    map Right (named "document" pos name) <> lintExpression known (Declared Map.empty results Nothing refinements) expr


-- An expression's lints, wherever it is written, read before Canon. A case is read against the
-- types of the parameters around it, if there are any.
lintExpression :: Lat.Known -> Declared -> S.Expr -> [Finding]
lintExpression known declared expr =
    map Right (concatMap ($ expr) [ lintFns, lintPatterns, lintHeads ]) <> lintCases known declared expr
    <> lintWheres expr


-- A where's bindings and the wheres inside them, read as written, a where being the form
-- (let (%binder name value …) e) before Canon. A name a where binds that a where around it binds
-- is refused at the inner binding, so no binding shadows another.
lintWheres :: S.Expr -> [Finding]
lintWheres = walk Set.empty
    where
    walk :: Set.Set Text -> S.Expr -> [Finding]
    walk around = \case
        S.Form _ [S.Symbol _ "let", S.Form _ items, body]
            | Just bindings <- whereBindings items
            -> inWhere around bindings body

        S.Form _ exprs          -> concatMap (walk around) exprs
        S.Chain _ first rest    -> walk around first <> concatMap (walk around . snd) rest
        S.Asserted _ _ e        -> walk around e
        S.Required _ _ _ e      -> walk around e
        _leaf                   -> []

    -- A where: each of its names a where around it binds is refused, and its values and its body
    -- are read with its names added to those around them
    inWhere :: Set.Set Text -> [(Text, SourcePos, S.Expr)] -> S.Expr -> [Finding]
    inWhere around bindings body =
           [ Left (OuroError at (shadowedByWhere name)) | (name, at, _) <- bindings, name `Set.member` around ]
        <> concat [ walk within value | (_, _, value) <- bindings ]
        <> walk within body
        where
        within = around <> Set.fromList [ name | (name, _, _) <- bindings ]

    -- A where's bindings, each a %binder and its value, in turn
    whereBindings :: [S.Expr] -> Maybe [(Text, SourcePos, S.Expr)]
    whereBindings = \case
        [] -> Just []

        -- A binding: its name, where it is written, and its value
        S.Form at [S.Symbol _ "%binder", S.Literal _ (S.Str name)] : value : rest
            -> ((name, at, value) :) <$> whereBindings rest

        _notBindings -> Nothing


-- A function's or a document's name, not in snake_case
named :: Text -> SourcePos -> Text -> [OuroWarning]
named kind pos name = case kebabCase name of
    Just kebab -> [OuroWarning pos (notSnakeCase kind name kebab)]
    Nothing    -> []


-- What the lattice knows of a module: whether a value written in a type is in a built-in, as a
-- value is checked, and the domain each of its refinements declares, given its arguments. An
-- imported refinement is not yet read, so nothing is known of it.
knownOf :: M.Module -> Lat.Known
knownOf ouroModule = Lat.Known
    { Lat.singletonIn    = singletonInBuiltIn
    , Lat.declaredDomain = \name given -> Map.lookup name domains
                                          >>= \(arguments, ty) -> R.instantiate arguments ty given
    , Lat.relationHolds  = relationHolds
    }
    where
    -- A built-in relation run on values written, as a value is checked: pure, so it is decided
    relationHolds name given value = case Map.lookup name primitiveRegistry of
        Just handler -> case runReader (handler here (map singletonValue (value : given))) L.emptyEnv of
                            L.Primitive (I.Boolean held) -> Just held
                            _noAnswer                    -> Nothing
        Nothing      -> Nothing

    here = initialPos "lattice"

    -- Each refinement's arguments' names, every parameter after its subject, and its subject's type
    domains = Map.fromList
        [ (name, (map S.paramName arguments, ty))
        | M.SomeFunction (M.Function M.RefinementKind _ name _ (S.Param _ (Just (_, ty)) _ : arguments) _ _)
              <- Map.elems (ouroModule ^. M.functionRegistry) ]


-- A function named after a name the module's prelude puts in scope, which it replaces, warned of
-- with the prelude it comes from. Read once the prelude is loaded, as the prelude is the project's.
lintPrelude :: Maybe L.Imported -> M.Module -> [OuroWarning]
lintPrelude prelude ouroModule =
    [ OuroWarning pos (shadowedBuiltin (kindName f) name (Just (L.importedPath p)))
    | Just p <- [prelude]
    , f@(M.SomeFunction (M.Function _ pos name _ _ _ _)) <- Map.elems (ouroModule ^. M.functionRegistry)
    , isJust (L.definedIn p name) ]


-- Record patterns, retired until 0.10.0.0: a case branch's, which a refinement with binders
-- asks, ((∈ (record <k ↦ ?v>)) …), and a parameter's, a binder in its type. A record pattern
-- is open, so the refinement means the same. Array patterns wait for size and slices, which
-- give them their refinement, and a record pattern with a ?..rest hole has none yet. Read
-- before Canon.
lintPatterns :: S.Expr -> [OuroWarning]
lintPatterns = \case
    S.Form _ (S.Symbol _ "case" : (caseOf -> Just (_, subject, branches)))
        -> lintPatterns subject <> concatMap branch branches
    S.Form _ [S.Symbol _ "fn", S.Form _ params, body]
        -> concatMap recordParameter params <> lintPatterns body
    S.Form _ items
        -> concatMap lintPatterns items
    S.Asserted _ _ inner
        -> lintPatterns inner
    _leaf
        -> []

    where
    branch = \case
        S.Form _ (pattern : body)
            | isRecordPattern pattern
            -> OuroWarning (S.exprPos pattern) (deprecatedSyntax "a record pattern" asked) : concatMap lintPatterns body
        other
            -> lintPatterns other

    asked = "a type asked of the record: r | Record k -> ?v .. = …"


-- A parameter written as a record pattern, typed or not
recordParameter :: S.Expr -> [OuroWarning]
recordParameter = \case
    S.Asserted _ _ inner
        -> recordParameter inner
    pattern
        | isRecordPattern pattern
        -> [OuroWarning (S.exprPos pattern) (deprecatedSyntax "a record pattern" typed)]
        | otherwise
        -> []
    where
    typed = "a binder in the parameter's type: (r : Record k -> ?v ..)"


-- A record pattern without a ?..rest hole, which a record type with binders says exactly
isRecordPattern :: S.Expr -> Bool
isRecordPattern = \case
    S.Form _ elems -> any S.isAttrForm elems && not (any isRest elems)
    _notAForm      -> False
    where
    isRest = \case
        S.Hole _ name -> "?.." `T.isPrefixOf` name
        _other        -> False


-- A refinement's body that adds nothing to its signature: true, which leaves it out, or a type
-- asked of its subject, and, or and not over <x ∈ T>, (has x k), (eq x "a") and a relation of
-- the subject and values written, (gt x 1600), which its binder says, the domain met with it.
-- Read off the body as written, before Canon, never off what it computes: whether any other
-- body adds anything is undecidable, and nothing is said of it. A type the domain lies within
-- is a body always true, which adds nothing; one meeting the domain in nothing, a refinement no
-- value is in.
lintBody :: Lat.Known -> Text -> Text -> R.Type -> S.Expr -> [OuroWarning]
lintBody known name subject domain body = case (body, bodyType body) of
    (S.Literal pos (S.Bool True), _)
        -> [OuroWarning pos (bodyOfTrue name)]

    (_, Just asked)
        | Lat.within known domain asked
        -> [OuroWarning (S.exprPos body) (bodyOfTrue name)]
        | Lat.holdsNothing known (within asked)
        -> [OuroWarning (S.exprPos body) (emptyType (R.renderType (within asked)))]
        | otherwise
        -> [OuroWarning (S.exprPos body) (bodyIsAType name (R.renderType (Lat.simplify known (within asked))))]

    _theRefinementsOwn
        -> []

    where

    bodyType = \case
        S.Form _ [S.Symbol _ "and", a, b] -> R.Inter <$> bodyType a <*> bodyType b
        S.Form _ [S.Symbol _ "or", a, b]  -> R.Union <$> bodyType a <*> bodyType b
        S.Form _ [S.Symbol _ "not", a]    -> R.Minus (R.Named R.RValue) <$> bodyType a

        -- Of the subject: <x ∈ T>, prefix or infix, (has x k) and (eq x "a")
        S.Form _ [S.Symbol _ "in", S.Symbol _ x, written]
            | x == subject -> asType written
        S.Form _ [S.Symbol _ "%infix", S.Symbol _ x, S.Symbol _ "in", written]
            | x == subject -> asType written
        S.Form _ [S.Symbol _ "has", S.Symbol _ x, S.Symbol _ key]
            | x == subject -> Just (R.At (R.KeyAt key) (R.Named R.RValue))
        S.Form _ [S.Symbol _ "eq", S.Symbol _ x, value@(S.Literal _ _)]
            | x == subject -> singleton value
        -- and infix, ML's x == "a", its singleton too, never the relation Eq "a"
        S.Form _ [S.Symbol _ "%infix", S.Symbol _ x, S.Symbol _ "eq", value@(S.Literal _ _)]
            | x == subject -> singleton value

        -- A relation of the subject and values written, prefix or infix: (gt x 1600)
        S.Form _ (S.Symbol _ op : S.Symbol _ x : args@(_ : _))
            | x == subject, isJust (relationRule op) -> R.Applied op <$> traverse singleton args
        S.Form _ [S.Symbol _ "%infix", S.Symbol _ x, S.Symbol _ op, arg]
            | x == subject, isJust (relationRule op) -> R.Applied op . pure <$> singleton arg

        _notAType -> Nothing

    -- A type naming the subject is the refinement's own question, <r ∈ r>, which no signature
    -- can ask, its types being read before the subject is given
    asType written = case S.readType written of
        Right ty | subject `notElem` R.definedNames ty -> Just ty
        _unreadOrSelfNamed                             -> Nothing

    -- A text or a number; a boolean in a type is refused
    singleton value = case S.readType value of
        Right ty@(R.Is (R.IsText _))   -> Just ty
        Right ty@(R.Is (R.IsNumber _)) -> Just ty
        _noSingleton                   -> Nothing

    -- The domain met with the type asked: a complement taken within it, and value meeting nothing
    within asked = case (domain, asked) of
        (R.Named R.RValue, _)                    -> asked
        (_, R.Minus (R.Named R.RValue) excluded) -> R.Minus domain excluded
        _otherwise                               -> R.Inter domain asked


-- A case's parts as written before Canon: the result type it states, if any, (case ⊢ T s …),
-- its subject and its branches
caseOf :: [S.Expr] -> Maybe (Maybe S.Expr, S.Expr, [S.Expr])
caseOf = \case
    S.Symbol _ "assert" : written : subject : branches -> Just (Just written, subject, branches)
    subject : branches                                -> Just (Nothing, subject, branches)
    []                                                -> Nothing


-- A case's heads written another way, retired until 0.10.0.0: (∈ T), a head being a type written
-- raw, (T …); and (when c), no refinement, replaced by a section where c is a built-in relation of
-- the subject with values written or named, ((gt limit) …), and otherwise by a case on c. A head
-- of literals alone is an array pattern, matched by value. Read before Canon, which expands
-- conditions.
lintHeads :: S.Expr -> [OuroWarning]
lintHeads = \case
    S.Form _ (S.Symbol _ "case" : (caseOf -> Just (_, subject, branches)))
        -> concatMap (head' subject) branches <> concatMap lintHeads (subject : branches)
    S.Form _ items
        -> concatMap lintHeads items
    S.Asserted _ _ inner
        -> lintHeads inner
    _leaf
        -> []

    where
    head' subject = \case
        S.Form _ [S.Form hPos [S.Symbol _ "in", _], _]
            -> [OuroWarning hPos (deprecatedSyntax "∈ T heading a branch" "T alone, a head being a type: x | T = …")]
        S.Form _ [S.Form hPos (S.Symbol _ "when" : condition), _]
            -> [OuroWarning hPos (deprecatedSyntax "When c heading a branch" (replacing subject condition))]
        _otherHead
            -> []

    -- A relation of the subject, its other arguments written or named, is the relation given all
    -- but the subject; any other condition, about something else, is a case on it
    replacing subject condition = case (subject, condition) of
        (S.Symbol _ name, [S.Form _ (S.Symbol _ op : S.Symbol _ first : given)])
            | first == name, isJust (relationRule op), Just written <- traverse atom given
            -> "x | " <> T.unwords (typeName op : written) <> " = …"
        _otherCondition
            -> "a case on the condition: c | (true) = … | otherwise = …"

    atom = \case
        S.Literal _ (S.Str s)                             -> Just (R.renderType (R.Is (R.IsText s)))
        S.Literal _ (S.Num n)                             -> Just (R.renderType (R.Is (R.IsNumber n)))
        S.Symbol _ name | not ("/" `T.isInfixOf` name)    -> Just name
        _computed                                         -> Nothing


-- A case's branches that are never taken: one asking a type that meets the subject's in nothing,
-- the subject a parameter of a declared type or a value written; and one asking a type within
-- an earlier branch's, which takes every value it would. A branch asks a type when its head is
-- (∈ T) or a value, its singleton; any other head, a guard, a pattern or otherwise, asks nothing
-- the lattice reads, and is passed over. A type that holds nothing is the empty-type warning's.
-- A branch whose known result shares nothing with the type the case states is an error.
-- Read before Canon, where a case is as written.
lintCases :: Lat.Known -> Declared -> S.Expr -> [Finding]
lintCases known declared = \case
    S.Form casePos (S.Symbol _ "case" : (caseOf -> Just (written, subject, branches)))
        -> map Right (unreachable [] branches) <> results <> lintCases known unstated subject
           <> concatMap branchCases branches
        where
        subjectType = declaredType subject

        -- A branch's result is the case's value, so a case there is stated as this one is; its
        -- head states nothing
        branchCases = \case
            S.Form _ [h, body] -> lintCases known unstated h <> lintCases known (statedAs stated) body
            other              -> lintCases known unstated other

        -- The type the model states the case gives: its own, (case ⊢ T …), or the function's
        -- result, the case its body. Each branch's result whose type is known is judged against
        -- it, one disjoint refused at the branch; with none stated, results of more than one
        -- kind are a type the model has not stated.
        stated  = maybe (declaredContext declared) typeOf written
        bodies  = [ body | S.Form _ [_, body] <- branches ]
        results = case stated of
            Just ty -> [ Left (OuroError (S.exprPos body) (branchOutside (R.renderType given) (R.renderType ty)))
                       | body <- bodies, Just given <- [declaredType body]
                       , Lat.holdsNothing known (R.Inter given ty) ]
            Nothing -> case Set.toList (Set.unions [ Lat.heldKinds known t | Just t <- map declaredType bodies ]) of
                           kinds@(_ : _ : _) -> [Right (OuroWarning casePos (unstatedResult (kindsText kinds)))]
                           _oneOrNone        -> []

        kindsText kinds = T.intercalate " or " [ "a " <> kindName' k | k <- kinds ]
        kindName' = \case
            Lat.KText       -> "text"
            Lat.KNumber     -> "number"
            Lat.KBoolean    -> "boolean"
            Lat.KRecord     -> "record"
            Lat.KArray      -> "sequence"
            Lat.KProcedure  -> "procedure"
            Lat.KRefinement -> "refinement"

        -- An expression's type as declared: a parameter's; an assertion's, <x ⊢ T>; a call's
        -- declared result, the module's function's before a built-in's, a defined function's
        -- checked as it returns and a built-in's tested; a case's that states one; a literal's
        -- singleton. A call of a name a let binds is not told apart from the module's function,
        -- a let being rare there.
        declaredType expr = case expr of
            S.Symbol _ name                                           -> Map.lookup name (declaredParams declared)
            S.Literal _ (S.Str _)                                     -> typeOf expr
            S.Literal _ (S.Num _)                                     -> typeOf expr
            S.Literal _ (S.Bool _)                                    -> typeOf expr
            S.Form _ [S.Symbol _ "%infix", _, S.Symbol _ "assert", t] -> typeOf t
            S.Form _ [S.Symbol _ "assert", _, t]                      -> typeOf t
            S.Form _ (S.Symbol _ "case" : S.Symbol _ "assert" : t : _) -> typeOf t
            S.Form _ (S.Symbol _ f : _)                               -> declaredResult f
            _unknown                                                  -> Nothing

        declaredResult f = case Map.lookup f (declaredResults declared) of
            Just ty -> Just ty
            Nothing -> signatureResult <$> Map.lookup f builtinSignatures

        -- What reaches each branch: the subject's type met with its head, less the earlier heads.
        -- Nothing, the branch is never taken, its head disjoint from the subject or covered by
        -- the earlier heads, one or several together; otherwise a head certainly sharing values
        -- with an earlier one, neither within the other, crosses it.
        unreachable earlier = \case
            branch : rest
                | Just (pos, asked) <- askedBy branch, not (Lat.holdsNothing known asked)
                -> let next     = unreachable (earlier <> [asked]) rest
                       reaching = maybe asked (`R.Inter` asked) subjectType
                   in case (subjectType, find (Lat.within known reaching) earlier, earlier) of
                          (Just ty, _, _)
                              | Lat.holdsNothing known reaching
                              -> OuroWarning pos (unreachableBranch (neverIn ty asked)) : next
                          (_, Just taken, _)
                              -> OuroWarning pos (unreachableBranch (takenBy taken)) : next
                          (_, Nothing, first : more)
                              | Lat.within known reaching (foldl R.Union first more)
                              -> OuroWarning pos (unreachableBranch (takenByAll earlier)) : next
                          _reachable
                              -> crossings pos asked earlier <> next
                | otherwise
                -> unreachable earlier rest
            []
                -> []

        -- The first earlier head this one crosses, if any: certainly sharing values, neither
        -- within the other
        crossings pos asked earlier =
            take 1 [ OuroWarning pos (crossingHeads (R.renderType e) (shared e))
                   | e <- earlier
                   , Lat.certainlyMeet known e asked
                   , not (Lat.within known e asked), not (Lat.within known asked e) ]
            where
            shared e = R.renderType (Lat.simplify known (R.Inter e asked))

        neverIn ty asked = "the subject is in " <> R.renderType ty
                        <> ", which shares no value with " <> R.renderType asked
        takenBy taken    = "an earlier branch, asking " <> R.renderType taken <> ", takes every value it would"
        takenByAll heads = "the earlier branches, asking " <> T.intercalate ", " (map R.renderType heads)
                        <> ", take every value it would between them"

    -- An assertion states the type of what it asserts, (x | … ) :: Line, as a function's result
    -- does its body
    S.Form _ [S.Symbol _ "assert", x, t]                      -> lintCases known (statedAs (typeOf t)) x
    S.Form _ [S.Symbol _ "%infix", x, S.Symbol _ "assert", t] -> lintCases known (statedAs (typeOf t)) x
    S.Asserted _ t x                                          -> lintCases known (statedAs (Just t)) x

    -- A let's body is the let's value, stated as it is; its bindings are not
    S.Form _ [S.Symbol _ "let", bindings, body]               -> lintCases known unstated bindings
                                                                 <> lintCases known declared body

    -- Any other part of an expression, an argument, an operand, an element or a record's value,
    -- is no value the stated type states
    S.Form _ items                                            -> concatMap (lintCases known unstated) items
    _leaf                                                     -> []

    where
    unstated   = declared { declaredContext = Nothing }
    statedAs t = declared { declaredContext = t }

    -- The type a well-formed branch asks: (∈ T), a comparison with values written, as Canon reads
    -- one, or a value written, its singleton. A malformed branch is the parser's to report.
    askedBy = \case
        S.Form _ [S.Form hPos [S.Symbol _ "in", written], _body] -> (,) hPos <$> typeOf written
        S.Form _ [section@(S.Form hPos (S.Symbol _ op : operands@(_ : _))), _body]
            | op `elem` guardOperators, all writtenValue operands -> (,) hPos <$> typeOf section
        S.Form _ [value@(S.Literal hPos lit), _body]
            | scalar lit                                          -> (,) hPos <$> typeOf value
        S.Form _ [name@(S.Symbol hPos n), _body]
            | n /= "otherwise"                                    -> (,) hPos <$> typeOf name
        S.Form _ [written@(S.Form hPos (S.Symbol _ op : _)), _body]
            | op `notElem` ("when" : "satisfies" : guardOperators) -> (,) hPos <$> typeOf written
        _asksNoType                                               -> Nothing

    writtenValue = \case
        S.Literal _ (S.Str _) -> True
        S.Literal _ (S.Num _) -> True
        _computed             -> False

    typeOf = either (const Nothing) Just . S.readType

    scalar = \case
        S.Str  _ -> True
        S.Num  _ -> True
        S.Bool _ -> True
        _empty   -> False


-- A function's parameters declared with a type, by name, that its body never binds again: a
-- name a let, a fn, a pattern's hole or a binder binds anywhere in the body is left out, so a
-- case on it is never read against the wrong type
typedParameters :: [S.Param] -> [S.Expr] -> Map.Map Text R.Type
typedParameters params body =
    Map.fromList [ (name, ty) | S.Param name (Just (_, ty)) Nothing <- params, Set.notMember name rebound ]
    where
    rebound = Set.fromList (concatMap bound body)

    bound = \case
        S.Form _ [S.Symbol _ "%binder", S.Literal _ (S.Str name)] -> [name]
        S.Form _ (S.Symbol _ "fn" : S.Form _ ps : rest)          -> concatMap names ps <> concatMap bound rest
        S.Hole _ hole                                            -> [T.dropWhile (`elem` ['?', '.']) hole]
        S.Form _ items                                           -> concatMap bound items
        S.Asserted _ _ inner                                     -> bound inner
        _leaf                                                    -> []

    names = \case
        S.Symbol _ name      -> [name]
        S.Form _ items       -> concatMap names items
        S.Asserted _ _ inner -> names inner
        S.Hole _ hole        -> [T.dropWhile (`elem` ['?', '.']) hole]
        _leaf                -> []


-- lintTypes.
--
-- Checks the types written in the module after Canon, when an assertion in an expression,
-- <x ⊢ (record)>, and a fn's binder are typed nodes too: every parameter's and result's type,
-- and every assertion in a function's or a graph's body. (record), a record type with no
-- keys, is every record, which record already says. A type that holds no value, as far as the
-- lattice knows, is an error where a value is required of it, a parameter's, a result's or an
-- assertion's, and warned of where it is only asked, a refinement's subject, its domain, or the
-- type ∈ asks. And a refinement declared over value, <x ⊢ value>, says nothing about its subject.
lintTypes :: M.Module -> [Finding]
lintTypes ouroModule =
       concat [ concat (zipWith (paramType (M.declarationOf kind)) [0 :: Int ..] params) <> resultType result
                <> assertedTypes written body <> map Right (assertions body)
              | M.SomeFunction (M.Function kind _ _ _ params result body)
                    <- Map.elems (ouroModule ^. M.functionRegistry) ]
    <> map Right (concatMap overValueDomain (Map.elems (ouroModule ^. M.functionRegistry)))
    <> concat [ assertedTypes written expr <> map Right (assertions expr)
              | M.Graph _ _ expr <- Map.elems (ouroModule ^. M.graphRegistry) ]
    where
    known = knownOf ouroModule

    -- A type where it is written: (record) in it, or nothing in it at all, an error where a value
    -- is required of it, Just how it is required, and a warning where it is only asked
    typeWritten requiredAs pos ty = map Right (emptyRecords pos ty) <> case (Lat.holdsNothing known ty, requiredAs) of
        (True, Just as) -> [Left (OuroError pos (emptyTypeRequired (R.renderType ty) as))]
        (True, Nothing) -> [Right (OuroWarning pos (emptyType (R.renderType ty)))]
        (False, _)      -> []

    -- An assertion's type, or the type ∈ asks, a refinement around the subject hole
    written pos ty = \case
        S.Hole _ "%subject" -> typeWritten Nothing pos ty
        _asserted           -> typeWritten (Just "an assertion's type") pos ty

    -- A boolean as the whole of a parameter's, a result's or an assertion's type, <flag ⊢ true>,
    -- (eq true): a constant in disguise. A question's type, a case head's among them, asks of a
    -- value, and is not one; nor is a boolean inside a record type, the data's own shape.
    flagged pos ty = case ty of
        R.Is (R.IsBoolean _)                      -> [OuroWarning pos (booleanInSignature (R.renderType ty))]
        R.Applied "eq" [R.Is (R.IsBoolean _)]     -> [OuroWarning pos (booleanInSignature (R.renderType ty))]
        R.Bind _ t                                -> flagged pos t
        _statesMore                               -> []

    assertions = \case
        S.Asserted _ _ (S.Hole _ "%subject") -> []
        S.Asserted pos ty inner              -> flagged pos ty <> assertions inner
        S.Form _ items                       -> concatMap assertions items
        _leaf                                -> []

    -- A refinement whose subject, its first parameter, is declared over value
    overValueDomain :: M.SomeFunction -> [OuroWarning]
    overValueDomain = \case
        M.SomeFunction (M.Function M.RefinementKind _ name _ (S.Param _ (Just (pos, R.Named R.RValue)) _ : _) _ _)
            -> [OuroWarning pos (refinementOverValue name)]

        _otherFunction
            -> []

    -- A refinement's subject, its first parameter, is its domain, asked of a value; any other
    -- parameter's type is required of its argument
    paramType kind index = \case
        S.Param name (Just (pos, ty)) _ -> typeWritten (required kind index name) pos ty <> map Right (flagged pos ty)
        _untyped                        -> []

    required declaration index name = case (declaration, index) of
        (M.Refinement, 0) -> Nothing
        _anArgument       -> Just ("the type of the parameter " <> valueName name)

    resultType = \case
        Just (pos, ty) -> typeWritten (Just "the result type") pos ty <> map Right (flagged pos ty)
        Nothing        -> []


-- Every assertion in an expression, however deep, its type checked as given, with what it is
-- asserted of: a fn's binders and the types ∈ asks, around the subject hole, are among them
-- after Canon
assertedTypes :: (SourcePos -> R.Type -> S.Expr -> [a]) -> S.Expr -> [a]
assertedTypes check = \case
    S.Asserted pos ty inner -> check pos ty inner <> assertedTypes check inner
    S.Form     _ items      -> concatMap (assertedTypes check) items
    _leaf                   -> []


-- (record) wherever a type holds it: on its own, in ∪ ∩ ∖, in an array, or at another
-- record type's key
emptyRecords :: SourcePos -> R.Type -> [OuroWarning]
emptyRecords pos = \case
    R.RecordOf _ []  -> [OuroWarning pos emptyRecordType]
    R.RecordOf _ ps  -> concatMap (emptyRecords pos . snd) ps
    R.ArrayOf  t     -> emptyRecords pos t
    R.At       _ t   -> emptyRecords pos t
    R.Bind     _ t   -> emptyRecords pos t
    R.Is       _     -> []
    R.Applied  _ ts  -> concatMap (emptyRecords pos) ts
    R.Union    a b   -> emptyRecords pos a <> emptyRecords pos b
    R.Inter    a b   -> emptyRecords pos a <> emptyRecords pos b
    R.Minus    a b   -> emptyRecords pos a <> emptyRecords pos b
    R.Named    _     -> []


-- The compiler's own spelling of a name with capitals or underscores, kebab-case, or Nothing
-- when it has neither. A capital after a lowercase letter or a digit starts a new word, so
-- makePlace is make-place, which a message writes as ML does, make_place.
kebabCase :: Text -> Maybe Text
kebabCase name
    | T.any (\c -> isUpper c || c == '_') name = Just (T.pack (go ' ' (T.unpack name)))
    | otherwise                                = Nothing
    where
    go _ [] = []
    go prev (c : cs)
        | c == '_'                                = '-' : go c cs
        | isUpper c, isLower prev || isDigit prev = '-' : toLower c : go c cs
        | otherwise                               = toLower c : go c cs


-- Finds every (fn (args) expr) and checks its result
lintFns :: S.Expr -> [OuroWarning]
lintFns = \case
    S.Form _ [S.Symbol _ "fn", S.Form _ _, body] -> lintResult "fn" body <> lintFns body
    S.Form     _ exprs                           -> concatMap lintFns exprs
    S.Asserted _ _ expr                          -> lintFns expr
    _leaf                                        -> []


lintResult :: Text -> S.Expr -> [OuroWarning]
lintResult owner = \case
    S.Form pos [S.Literal _ lit]
        | Just val <- plainValue lit -> [OuroWarning pos (parenthesisedResult owner val)]
    _otherResult                     -> []

    where
    plainValue :: S.LiteralValue -> Maybe Text
    plainValue = \case
        S.Str  t     -> Just ("\"" <> t <> "\"")
        S.Num  n     -> Just (renderNum n)
        S.Bool True  -> Just "true"
        S.Bool False -> Just "false"
        _emptyValue  -> Nothing

    renderNum :: Double -> Text
    renderNum n
        | n == fromInteger (round n) = T.pack (show (round n :: Integer))
        | otherwise                  = T.pack (show n)


-- What a function is called in a warning: by its kind, a refinement or a procedure
kindName :: M.SomeFunction -> Text
kindName = \case
    M.SomeFunction (M.Function M.RefinementKind _ _ _ _ _ _) -> "refinement"
    M.SomeFunction (M.Function M.ProcedureKind _ _ _ _ _ _)  -> "procedure"
