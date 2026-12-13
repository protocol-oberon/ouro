{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

module Data.Ouro.Error.Linter where

import           Data.Char                   (isDigit, isLower, isUpper, toLower)
import           Data.Containers.ListUtils   (nubOrd)
import qualified Data.Map.Strict             as Map
import           Data.List                   (find)
import           Data.Ouro.Error.Diagnostics (bodyIsAType, bodyOfTrue, booleanInSignature, conservesNothing,
                                              crossingHeads,
                                              deprecatedSyntax, emptyRecordType, emptyType, notKebabCase,
                                              resultOutside, unreachableBranch, unstatedResult,
                                              parenthesisedResult,
                                              procedureOfNoParameters,
                                              refinementNamedAsVariable,
                                              refinementOverValue,
                                              shadowedBuiltin,
                                              tripleQuotedString,
                                              undocumentedRefinement)
import           Data.Ouro.Error.Types       (OuroWarning (..))
import           Data.Maybe                  (isJust)
import           Data.Ouro.Lisp.Eval.Prelude  (kernelNames)
import qualified Data.Ouro.Lisp.Eval.Types   as L
import           Data.Ouro.Lisp.Function     (specialForms)
import qualified Data.Ouro.Lisp.Module.Types as M
import qualified Data.Ouro.Lisp.Surface      as S
import qualified Data.Ouro.Lisp.Tokens       as Tkn
import           Data.Ouro.ML.Spelling       (typeName, valueName)
import           Control.Monad.Reader        (runReader)
import qualified Data.Ouro.Internal.Expr     as I
import           Data.Ouro.Lisp.Canon.Guards (guardOperators)
import           Data.Ouro.Lisp.Eval.Builtins (primitiveRegistry)
import           Data.Ouro.Lisp.Eval.Signatures (Signature (..), builtinSignatures, relationRule)
import           Data.Ouro.Refinement.Check  (singletonInBuiltIn, singletonValue)
import qualified Data.Ouro.Refinement.Lattice as Lat
import qualified Data.Ouro.Refinement.Type   as R
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Lens.Micro                  ((^.))
import           Text.Megaparsec             (SourcePos (sourceColumn, sourceLine), initialPos, unPos)


-- Checks the tokens, for what the parsed tree does not keep. (WRN0000, a string after the old
-- hash-marked empty record or array, was read here, and retired: gap 41.)
lintTokens :: [Tkn.Token] -> [OuroWarning]
lintTokens =
    \case
     -- A define/procedure of no parameters, (define/procedure c () value) or with a return
     -- type, (define/procedure c ⊢ string () value), is a constant: define/constant says so.
     -- The parsed tree does not keep which keyword was written, so it is found in the tokens.
     (Tkn.Token pos Tkn.OpenParen : more@(Tkn.Token _ Tkn.DefineProcedure : Tkn.Token _ (Tkn.Symbol name) : rest))
         | Tkn.Token _ Tkn.OpenParen : Tkn.Token _ Tkn.CloseParen : _ <- afterReturnType rest
         -> OuroWarning pos (procedureOfNoParameters name) : lintTokens more

     -- graph, the old name of document: it still works, with a warning that names document
     (Tkn.Token pos Tkn.RetiredGraph : rest)
         -> OuroWarning pos (deprecatedSyntax "graph" "document") : lintTokens rest

     -- string, the old name of text, read as text wherever it is written
     (Tkn.Token pos (Tkn.Symbol "string") : rest)
         -> OuroWarning pos (deprecatedSyntax "string" "text") : lintTokens rest

     -- function, procedure and refinement together, which nothing does alike: a refinement is
     -- a set, asked and asserted, and a procedure is called
     (Tkn.Token pos (Tkn.Symbol "function") : rest)
         -> OuroWarning pos (deprecatedSyntax "function" "procedure, or refinement") : lintTokens rest

     -- (record :k p), the old record type, now built from maplet types, (record <k ↦ p>). A
     -- record form is only ever a type, values being made, so it cannot be read for one.
     (Tkn.Token pos Tkn.OpenParen : Tkn.Token _ (Tkn.Symbol "record") : rest@(Tkn.Token _ (Tkn.Attr _) : _))
         -> OuroWarning pos (deprecatedSyntax "(record :k p)" "(record <k ↦ p>)") : lintTokens rest

     -- The old hash-marked spellings still work until 0.8.0.0, each with a warning that names
     -- what replaces it. A refinement's, written as a definition's return type, is now ⊢ p
     (Tkn.Token _ definer : Tkn.Token _ (Tkn.Symbol _) : Tkn.Token pos (Tkn.RetiredRefinement p) : rest)
         | definer `elem` [Tkn.DefineProcedure, Tkn.DefineConstant]
         -> OuroWarning pos (deprecatedSyntax ("#" <> p) ("⊢ " <> p)) : lintTokens rest
     (Tkn.Token _ (Tkn.Symbol "fn") : Tkn.Token pos (Tkn.RetiredRefinement p) : rest)
         -> OuroWarning pos (deprecatedSyntax ("#" <> p) ("⊢ " <> p)) : lintTokens rest

     -- A refinement at the end of a form is satisfies's, which asks: a case head's
     -- (satisfies #p) is now (∈ p), and (satisfies x #p) is <x ∈ p>
     (Tkn.Token pos Tkn.OpenParen : Tkn.Token _ (Tkn.Symbol "satisfies") : Tkn.Token _ (Tkn.RetiredRefinement p)
        : rest@(Tkn.Token _ Tkn.CloseParen : _))
         -> OuroWarning pos (deprecatedSyntax ("(satisfies #" <> p <> ")") ("(∈ " <> p <> ")")) : lintTokens rest
     (Tkn.Token pos (Tkn.RetiredRefinement p) : rest@(Tkn.Token _ Tkn.CloseParen : _))
         -> OuroWarning pos (deprecatedSyntax ("(satisfies x #" <> p <> ")") ("<x ∈ " <> p <> ">")) : lintTokens rest

     -- Anywhere else it asserts, as <x ⊢ p> does, of a value or a parameter
     (Tkn.Token pos (Tkn.RetiredRefinement p) : rest)
         -> OuroWarning pos (deprecatedSyntax ("#" <> p) ("<x ⊢ " <> p <> ">")) : lintTokens rest

     (Tkn.Token pos Tkn.RetiredEmptyRecord : rest)
         -> OuroWarning pos (deprecatedSyntax "#record-empty" "(make record)") : lintTokens rest
     (Tkn.Token pos Tkn.RetiredEmptyArray : rest)
         -> OuroWarning pos (deprecatedSyntax "#array-empty" "(make array)") : lintTokens rest

     -- """Spring""": an empty string, then a string opening where it closed, two columns on,
     -- which only a triple quote writes; "" "x", written apart, is two strings
     (Tkn.Token pos (Tkn.String "") : rest@(Tkn.Token next (Tkn.String _) : more))
         | sourceLine next == sourceLine pos
         , unPos (sourceColumn next) == unPos (sourceColumn pos) + 2
         -> OuroWarning pos tripleQuotedString : lintTokens more
         | otherwise
         -> lintTokens rest

     -- Structural recursion to keep scanning down the token stream
     (_ : rest) -> lintTokens rest
     []         -> []

    where
    -- The tokens after a definition's return type, ⊢ and a refinement's name, or a refinement in
    -- its old spelling, if it has one
    afterReturnType = \case
        Tkn.Token _ (Tkn.Symbol "assert") : Tkn.Token _ (Tkn.Symbol _) : rest
                                                   -> rest
        Tkn.Token _ (Tkn.RetiredRefinement _) : rest -> rest
        tokens                                     -> tokens


-- lintModule.
--
-- Checks the parsed functions and graphs, each as a whole and then each expression in it, read
-- before Canon, as written.
lintModule :: M.Module -> [OuroWarning]
lintModule ouroModule =
       concatMap (lintFunction known refinements results)  (Map.elems (ouroModule ^. M.functionRegistry))
    <> concatMap (lintVariables (Map.keysSet (ouroModule ^. M.functionRegistry)))
                 (Map.elems (ouroModule ^. M.functionRegistry))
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
-- in Scheme, but worth saying; named in kebab-case; a record pattern among its parameters; each
-- expression of its body. Its result is one expression, and parentheses around a single plain
-- value make it an array, (fn () ("hello")) returning ["hello"], which is rarely what was
-- meant, unless a return type says what is meant. A refinement has a doc, the rule a value that
-- fails it is reported with, and a body that adds to its signature.
lintFunction :: Lat.Known -> Set.Set Text -> Map.Map Text R.Type -> M.SomeFunction -> [OuroWarning]
lintFunction known refinements results f@(M.SomeFunction (M.Function kind pos name doc params resultType written)) =
       shadowing
    <> named (kindName f) pos name
    <> concatMap recordParameter [ p | S.Param _ _ (Just p) <- params ]
    <> concatMap (lintExpression known declared) body
    <> result
    <> refinement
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

    -- A refinement named as a type variable is, a or ~element~: never one in this module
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


-- A document: named in kebab-case, and its expression
lintGraph :: Lat.Known -> Set.Set Text -> Map.Map Text R.Type -> M.HigherExpression 'M.GraphExpr -> [OuroWarning]
lintGraph known refinements results (M.Graph pos name expr) =
    named "document" pos name <> lintExpression known (Declared Map.empty results Nothing refinements) expr


-- An expression's lints, wherever it is written, read before Canon. A case is read against the
-- types of the parameters around it, if there are any.
lintExpression :: Lat.Known -> Declared -> S.Expr -> [OuroWarning]
lintExpression known declared expr =
    concatMap ($ expr) [ lintFns, lintShifts, lintKinds, lintPaths, lintPatterns, lintHeads, lintCases known declared
                       , lintCalls (declaredRefinements declared) ]


-- A refinement called, retired until 0.10.0.0: a refinement is a set, asked and asserted,
-- never called, so (titled x) is <x ∈ titled>; and one given where a procedure is called, the
-- function forall, exists, filter and map take second and fold third, is its question as a
-- procedure, (asks titled). Read before Canon.
lintCalls :: Set.Set Text -> S.Expr -> [OuroWarning]
lintCalls refinements = \case
    -- A case's branch heads are types, a refinement's name among them, so only its subject and
    -- each branch's result are looked into
    S.Form _ (S.Symbol _ "case" : (caseOf -> Just (_, subject, branches)))
        -> lintCalls refinements subject
           <> concat [ lintCalls refinements result | S.Form _ [_head, result] <- branches ]

    -- An assertion or a question, <x ⊢ T> or <x ∈ T>: its type is no call, only its value is looked into
    S.Form _ [S.Symbol _ op, value, _type]
        | op `elem` typeSigns
        -> lintCalls refinements value
    S.Form _ [S.Symbol _ "%infix", value, S.Symbol _ op, _type]
        | op `elem` typeSigns
        -> lintCalls refinements value

    S.Form pos items@(S.Symbol _ name : subject : given)
        | name `Set.member` refinements
        -> OuroWarning pos (deprecatedSyntax "a refinement called" (asked subject name given))
           : concatMap (lintCalls refinements) items
    S.Form _ items@(S.Symbol _ op : arguments)
        | Just (S.Symbol fPos f) <- calledArgument op arguments, f `Set.member` refinements
        -> OuroWarning fPos (deprecatedSyntax "a refinement given to be called" ("fn x => x ∈ " <> typeName f))
           : concatMap (lintCalls refinements) items
    S.Form _ items
        -> concatMap (lintCalls refinements) items
    S.Asserted _ _ inner
        -> lintCalls refinements inner
    _leaf
        -> []
    where
    typeSigns = ["in", "assert", "∈", "⊢", "satisfies"]

    -- x ∈ Titled, or x ∈ Vector Number 3 for one given arguments, as ML writes the question
    asked subject name given =
        valueOf subject <> " ∈ " <> typeName name <> foldMap ((" " <>) . argumentOf) given

    -- An argument: a built-in refinement or one of this module's by its type's name, another
    -- name as a value's
    argumentOf = \case
        S.Symbol _ n
            | n `Set.member` refinements || R.refinementNamed n /= R.RDefined n -> typeName n
        other                                                                 -> valueOf other

    valueOf = \case
        S.Symbol _ n          -> valueName n
        S.Literal _ (S.Str s) -> R.renderType (R.Is (R.IsText s))
        S.Literal _ (S.Num n) -> R.renderType (R.Is (R.IsNumber n))
        _computed             -> "x"

    calledArgument op arguments = case (op, arguments) of
        (_, _ : f : _) | op `elem` ["forall", "exists", "filter", "map"] -> Just f
        ("fold", _ : _ : f : _)                                           -> Just f
        _noFunction                                                       -> Nothing


-- A function's or a document's name, not in kebab-case
named :: Text -> SourcePos -> Text -> [OuroWarning]
named kind pos name = case kebabCase name of
    Just kebab -> [OuroWarning pos (notKebabCase kind name kebab)]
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


-- The built-ins that became their kind's, each warned of with the module's name for it: a
-- name that takes one kind is that kind's, and len and contains, which took either, name both.
-- + of a text literal is ++. Read by name, so a function of the project's own named len is
-- warned of too, as its definition already is.
lintKinds :: S.Expr -> [OuroWarning]
lintKinds = \case
    S.Form _ [S.Symbol pos "+", a, b]
        | any isText [a, b]                 -> OuroWarning pos (deprecatedSyntax "+ of texts" "++") : concatMap lintKinds [a, b]
    S.Symbol pos name
        | Just new <- Map.lookup name moved -> [OuroWarning pos (deprecatedSyntax name new)]
    -- A type names no built-in: ∪ there is the union of two types, never array/union
    S.Form _ [S.Symbol _ op, value, _written]
        | op `elem` ["assert", "in"]        -> lintKinds value
    S.Form _ [S.Symbol _ "in", _written]    -> []
    S.Form _ (S.Symbol _ "%infix" : value : S.Symbol _ op : _types)
        | op `elem` ["assert", "in"]        -> lintKinds value
    S.Form _ items                          -> concatMap lintKinds items
    S.Asserted _ _ inner                    -> lintKinds inner
    _leaf                                   -> []

    where
    isText = \case
        S.Literal _ (S.Str _) -> True
        _other                -> False

    moved = Map.fromList $
           [ ("len", "text/length or array/length"), ("contains", "text/contains or array/contains"), ("join", "text/join-with") ]
        <> [ (name, "text/" <> name)  | name <- ["split", "upper-case", "lower-case", "trim", "starts-with", "ends-with", "slice", "pad-start", "replace-all"] ]
        <> [ (name, "array/" <> name) | name <- ["zip", "distinct", "union", "intersect", "setminus", "subset", "unions", "intersections"] ]


-- The reads retired until 0.10.0.0: get, whose part a binder names where the record is asked,
-- in a parameter's type or a case branch's refinement; get-or, whose default image or case
-- states; and a path or an index in has, which asks of one key, a path being a nested type.
-- Read by name, before Canon, so a get inside -> is read too.
lintPaths :: S.Expr -> [OuroWarning]
lintPaths = \case
    S.Form _ (S.Symbol pos "get-or" : rest)
        -> OuroWarning pos (deprecatedSyntax "get-or" "image, or case with otherwise") : concatMap lintPaths rest
    S.Form _ (S.Symbol pos "get" : rest)
        -> OuroWarning pos (deprecatedSyntax "get" "a binder where the record is asked: <r ⊢ <k ↦ ?v>>, or ((∈ <k ↦ ?v>) …)")
           : concatMap lintPaths rest
    S.Form _ (S.Symbol pos "has" : target : path)
        | any isIndex path
        -> OuroWarning pos (deprecatedSyntax "an index in has" "a position in a type, <0 ↦ value>")
           : concatMap lintPaths (target : path)
    S.Form _ (S.Symbol pos "has" : target : path@(_ : _ : _))
        -> OuroWarning pos (deprecatedSyntax "a path in has" "has of one key, and a nested type, <a ↦ (has b)>")
           : concatMap lintPaths (target : path)
    S.Form _ items
        -> concatMap lintPaths items
    S.Asserted _ _ inner
        -> lintPaths inner
    _leaf
        -> []

    where
    isIndex = \case
        S.Literal _ (S.Num _) -> True
        _other                -> False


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

    asked = "a refinement asked of the record: ((∈ (record <k ↦ ?v>)) …)"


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
    typed = "a binder in the parameter's type: <r ⊢ (record <k ↦ ?v>)>"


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
-- raw, (T …); a branch of alternatives, (("a" "b") e), whose meaning is a union,
-- ((∪ "a" "b") e); and (when c), no refinement, replaced by a section where c is a built-in
-- relation of the subject with values written or named, ((gt limit) …), and otherwise by a case
-- on c. Read before Canon, which expands alternatives and conditions.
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
            -> [OuroWarning hPos (deprecatedSyntax "(∈ T) heading a branch" "T alone, a head being a type: (T …)")]
        S.Form _ [S.Form hPos (S.Symbol _ "when" : condition), _]
            -> [OuroWarning hPos (deprecatedSyntax "(when c) heading a branch" (replacing subject condition))]
        S.Form _ [S.Form hPos alternatives@(_ : _ : _), _]
            | all isValue alternatives
            -> [OuroWarning hPos (deprecatedSyntax "a branch of alternatives, ((a b) …)" "a union, ((∪ a b) …)")]
        _otherHead
            -> []

    -- A relation of the subject, its other arguments written or named, is the relation given all
    -- but the subject; any other condition, about something else, is a case on it
    replacing subject condition = case (subject, condition) of
        (S.Symbol _ name, [S.Form _ (S.Symbol _ op : S.Symbol _ first : given)])
            | first == name, isJust (relationRule op), Just written <- traverse atom given
            -> "((" <> T.unwords (op : written) <> ") …)"
        _otherCondition
            -> "(case c (true …) (otherwise …))"

    atom = \case
        S.Literal _ (S.Str s)                             -> Just (R.renderType (R.Is (R.IsText s)))
        S.Literal _ (S.Num n)                             -> Just (R.renderType (R.Is (R.IsNumber n)))
        S.Symbol _ name | not ("/" `T.isInfixOf` name)    -> Just name
        _computed                                         -> Nothing

    isValue = \case
        S.Literal _ (S.Str _)  -> True
        S.Literal _ (S.Num _)  -> True
        S.Literal _ (S.Bool _) -> True
        _notAValue             -> False


-- A case's branches that are never taken: one asking a type that meets the subject's in nothing,
-- the subject a parameter of a declared type or a value written; and one asking a type within
-- an earlier branch's, which takes every value it would. A branch asks a type when its head is
-- (∈ T) or a value, its singleton; any other head, a guard, a pattern or otherwise, asks nothing
-- the lattice reads, and is passed over. A type that holds nothing is the empty-type warning's.
-- Read before Canon, where a case is as written.
lintCases :: Lat.Known -> Declared -> S.Expr -> [OuroWarning]
lintCases known declared = \case
    S.Form casePos (S.Symbol _ "case" : (caseOf -> Just (written, subject, branches)))
        -> unreachable [] branches <> results <> lintCases known unstated subject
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
        -- it, one disjoint reported at the branch; with none stated, results of more than one
        -- kind are a type the model has not stated.
        stated  = maybe (declaredContext declared) typeOf written
        bodies  = [ body | S.Form _ [_, body] <- branches ]
        results = case stated of
            Just ty -> [ OuroWarning (S.exprPos body) (resultOutside (R.renderType given) (R.renderType ty))
                       | body <- bodies, Just given <- [declaredType body]
                       , Lat.holdsNothing known (R.Inter given ty) ]
            Nothing -> case Set.toList (Set.unions [ Lat.heldKinds known t | Just t <- map declaredType bodies ]) of
                           kinds@(_ : _ : _) -> [OuroWarning casePos (unstatedResult (kindsText kinds))]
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


-- The old spellings of a shift, each warned of with the operation that replaces it: + and -
-- of a date and a duration, written with a unit, (+ d (days 1)), or with thru; thru, which
-- only a shift through the end of a unit meant; and the shift whose duration's sign said its
-- direction. Read before Canon, which rewrites thru away.
lintShifts :: S.Expr -> [OuroWarning]
lintShifts = \case
    S.Form _ [S.Symbol pos op, a, b]
        | op `elem` ["+", "-"], Just replacement <- shiftWritten op a b
        -> OuroWarning pos (deprecatedSyntax ("(" <> op <> " date duration)") replacement) : concatMap operand [a, b]
    S.Form _ [S.Symbol pos "shift", date, duration]
        -> OuroWarning pos (deprecatedSyntax "shift" (shiftReplacement duration)) : lintShifts date <> operand duration
    S.Form _ (S.Symbol pos "thru" : rest)
        -> OuroWarning pos (deprecatedSyntax "thru" "shift/forward-through or shift/backward-through") : concatMap lintShifts rest
    S.Form _ items
        -> concatMap lintShifts items
    S.Asserted _ _ inner
        -> lintShifts inner
    _leaf
        -> []

    where
    -- What + or - of a unit's duration, or of a thru, is now written
    shiftWritten op a b = case (any isThru [a, b], any isUnit [a, b], op) of
        (True, _, "+")  -> Just "shift/forward-through"
        (True, _, _)    -> Just "shift/backward-through"
        (_, True, "+")  -> Just "shift/forward"
        (_, True, _)    -> Just "shift/backward"
        _notAShift      -> Nothing

    shiftReplacement duration = case isThru duration of
        True  -> "shift/forward-through"
        False -> "shift/forward or shift/backward"

    -- An operand already warned of with its shift: a thru's own warning is not repeated
    operand = \case
        S.Form _ (S.Symbol _ "thru" : rest) -> concatMap lintShifts rest
        other                               -> lintShifts other

    isThru = \case
        S.Form _ (S.Symbol _ "thru" : _) -> True
        _other                           -> False

    isUnit = \case
        S.Form _ [S.Symbol _ unit, _] -> unit `elem` ["years", "months", "days", "hours", "minutes", "seconds"]
        _other                        -> False


-- lintTypes.
--
-- Checks the types written in the module after Canon, when an assertion in an expression,
-- <x ⊢ (record)>, and a fn's binder are typed nodes too: every parameter's and result's type,
-- and every assertion in a function's or a graph's body. (record), a record type with no
-- keys, is every record, which record already says. A type that holds no value, as far as the
-- lattice knows, is warned of where it is written. And a refinement declared over value,
-- <x ⊢ value>, says nothing about its subject.
lintTypes :: M.Module -> [OuroWarning]
lintTypes ouroModule =
       concat [ concatMap paramType params <> resultType result <> assertedTypes written body <> assertions body
              | M.SomeFunction (M.Function _ _ _ _ params result body) <- Map.elems (ouroModule ^. M.functionRegistry) ]
    <> concatMap overValueDomain (Map.elems (ouroModule ^. M.functionRegistry))
    <> concat [ assertedTypes written expr <> assertions expr
              | M.Graph _ _ expr <- Map.elems (ouroModule ^. M.graphRegistry) ]
    where
    known = knownOf ouroModule

    -- A type where it is written: (record) in it, or nothing in it at all
    written pos ty = emptyRecords pos ty <> case Lat.holdsNothing known ty of
        True  -> [OuroWarning pos (emptyType (R.renderType ty))]
        False -> []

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

    paramType = \case
        S.Param _ (Just (pos, ty)) _ -> written pos ty <> flagged pos ty
        _untyped                     -> []

    resultType = \case
        Just (pos, ty) -> written pos ty <> flagged pos ty
        Nothing        -> []


-- Every assertion in an expression, however deep, its type checked as given: a fn's binders and
-- the types ∈ asks are among them after Canon
assertedTypes :: (SourcePos -> R.Type -> [OuroWarning]) -> S.Expr -> [OuroWarning]
assertedTypes check = \case
    S.Asserted pos ty inner -> check pos ty <> assertedTypes check inner
    S.Form     _ items      -> concatMap (assertedTypes check) items
    _leaf                   -> []


-- (record) wherever a type holds it: on its own, in ∪ ∩ ∖, in an array, or at another
-- record type's key
emptyRecords :: SourcePos -> R.Type -> [OuroWarning]
emptyRecords pos = \case
    R.RecordOf []    -> [OuroWarning pos emptyRecordType]
    R.RecordOf pairs -> concatMap (emptyRecords pos . snd) pairs
    R.ArrayOf  t     -> emptyRecords pos t
    R.At       _ t   -> emptyRecords pos t
    R.Bind     _ t   -> emptyRecords pos t
    R.Is       _     -> []
    R.Applied  _ ts  -> concatMap (emptyRecords pos) ts
    R.Union    a b   -> emptyRecords pos a <> emptyRecords pos b
    R.Inter    a b   -> emptyRecords pos a <> emptyRecords pos b
    R.Minus    a b   -> emptyRecords pos a <> emptyRecords pos b
    R.Named    _     -> []


-- The kebab-case spelling of a name with capitals or underscores, or Nothing when it has
-- neither. A capital after a lowercase letter or a digit starts a new word, so makePlace
-- and make_place are both make-place.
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
