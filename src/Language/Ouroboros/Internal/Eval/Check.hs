{-# LANGUAGE GADTs #-}

{-|
Description : Monitored checks: a value checked against a type, in a role, with blame
Stability   : internal
-}
module Language.Ouroboros.Internal.Eval.Check where

import           Control.Monad.Reader                           (local)
import           Data.Function                                  ((&))
import           Data.Functor                                   ((<&>))
import qualified Data.Map.Strict                                as Map
import           Data.Maybe                                     (fromMaybe, isNothing)
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Language.Ouroboros.Internal.Base.Duration      (Duration (negative), parseDuration)
import           Language.Ouroboros.Internal.Base.Uri           (mkUri, uriParsed)
import           Language.Ouroboros.Internal.Core.Error         (ErrorContext (..), OuroError (..), TypeError (..))
import qualified Language.Ouroboros.Internal.Core.Json          as I
import qualified Language.Ouroboros.Internal.Core.Module        as M
import           Language.Ouroboros.Internal.Core.Names         (typeName, valueName)
import qualified Language.Ouroboros.Internal.Core.Requirement   as Q
import           Language.Ouroboros.Internal.Core.Signatures    (Signature (..), builtinSignatures)
import qualified Language.Ouroboros.Internal.Core.Type          as R
import           Language.Ouroboros.Internal.Core.Value         (EvalM, Expr (..))
import qualified Language.Ouroboros.Internal.Core.Value         as L
import           Language.Ouroboros.Internal.Diagnostic.Message (lexicalError, requirementFailed, typeMismatchHint,
                                                                 unknownRefinement, withBlurb)
import           Language.Ouroboros.Internal.Types.Builtin      (aValue, hasKind, kindOf, refinementOf, refinementTree)
import           Lens.Micro.Platform                            ((.~), (^.))
import           Text.Megaparsec                                (SourcePos)
import qualified Text.URI                                       as URI


-- What only the evaluator can do with a refinement defined in Ouro: name its domain, the type
-- its subject is declared with and where, and run it on a value, called where its type is
-- written, answering true or false with its doc, or the error the call is (no such refinement,
-- a procedure, a body that fails). The checker is given it, so that checking never depends on
-- the evaluator: layer 1 meets layer 0 here, and only here.
data Evaluator = Evaluator
    { domainOf    :: Text -> [R.Type] -> EvalM (Maybe (SourcePos, R.Type))
      -- A refinement defined in Ouro: its subject's type, given its arguments, each put in place
    , askedTypeOf :: Text -> [R.Type] -> EvalM (Maybe (SourcePos, R.Type, Maybe Text))
      -- The type a refinement's body asks of its subject, <x ∈ T> and nothing else, its arguments
      -- put in place, where it is written, and the refinement's doc; Nothing for any other body
    , runDefined  :: SourcePos -> Text -> [R.Type] -> L.Expr -> EvalM (Either L.Expr (Bool, Maybe Text))
      -- A refinement defined in Ouro run on a value and the arguments a type gives it
    , outsideSlot :: SourcePos -> Text -> [R.Type] -> EvalM (Maybe L.Expr)
      -- The first argument a type gives a refinement defined in Ouro outside its parameter's
      -- type, as its error; Nothing when each is in its slot
    , runRelation :: SourcePos -> Text -> [L.Expr] -> EvalM L.Expr
      -- A built-in relation called on its subject and the values given: true, false, or an error
    , definedAt   :: Text -> EvalM Bool
      -- Whether a name names a refinement defined in Ouro, where the type is checked
    , boundValue  :: SourcePos -> Text -> EvalM (Maybe L.Expr)
      -- What a name is bound to where a type is checked: a frame's, outward, or a constant's
      -- value; Nothing for a refinement's name, or a name nothing binds
    }


-- Checks an evaluated value against a type, required in a role, the type written at the first
-- position, the value at the second: the value itself, never converted, or a RefinementFailed
-- error at the value, its failure carrying the role. A type is a refinement by its name, or one
-- built from them with ∪ ∩ ∖, (array p) and (record :k p …).
--
-- A value that is an error is not outside any type: it is not yet a value, so it passes on as
-- itself, and is reported once, where it went wrong.
checkRefinement :: Evaluator -> Q.Role -> R.Type -> SourcePos -> SourcePos -> L.Expr -> EvalM L.Expr
checkRefinement ev role ty typePos pos evaluatedVal = case evaluatedVal of
    err@(EvalError _) -> pure err
    _value            -> checkValue ev role ty typePos pos evaluatedVal


-- The check of a value that is not an error
checkValue :: Evaluator -> Q.Role -> R.Type -> SourcePos -> SourcePos -> L.Expr -> EvalM L.Expr
checkValue ev role ty typePos pos evaluatedVal = case ty of
    R.Named refinement
        -> case refinement of
               R.RDefined name -> boundValue ev typePos name >>= \case
                   -- A refinement's argument, <x ∈ p>: the type it was given, its names already
                   -- those of where it was given, so none is looked for again here
                   Just (TypeValue given)
                       -> checkValue ev { boundValue = \_ _ -> pure Nothing } role given typePos pos evaluatedVal
                   -- A refinement given as a value, perhaps by another module: asked where it is
                   -- defined, its name that module's, with the calls being made kept
                   Just (FunctionClosure definedIn M.Refinement (given, _) _ _ _)
                       -> local (\here -> definedIn & L.callStack .~ (here ^. L.callStack))
                                (checkDefined ev role typePos pos given [] evaluatedVal)

                   -- A value, <m ⊢ n>: its singleton, if it has one; refused, the value is the error
                   Just err@(EvalError _)
                       -> pure err
                   Just value
                       | Just written <- singletonOf value
                       -> checkValue ev role (R.Is written) typePos pos evaluatedVal
                   Just value@(Primitive _)
                       -> pure (noSingleton name value)
                   Just value@(Array _)
                       -> pure (noSingleton name value)
                   Just value@(Record _)
                       -> pure (noSingleton name value)

                   -- A type variable, a or a1, where no refinement has its name: value, every
                   -- value in it, its conservation never checked at the boundary
                   _aRefinementsName
                       | R.isTypeVariable name
                       -> definedAt ev name >>= \case
                              True  -> checkDefined ev role typePos pos name [] evaluatedVal
                              False -> pure evaluatedVal
                       | otherwise
                       -> checkDefined ev role typePos pos name [] evaluatedVal
               builtIn         -> case builtInProblem builtIn evaluatedVal of
                                      Nothing              -> pure evaluatedVal
                                      Just (actual, blurb) -> pure (refinementFailure pos (failureOf role (R.Named builtIn) typePos evaluatedVal actual Nothing) blurb)

    -- ∪: in a or in b: b is asked only when the value is outside a. Outside both, no one part
    -- failed, so the trail stops at the union, and no rule below it is stated
    R.Union a b -> inType a >>= \case
        In         -> pure evaluatedVal
        Out {}     -> inType b >>= \case
                          In         -> pure evaluatedVal
                          Out {}     -> notIn [] Nothing mempty
                          Broken err -> pure err
        Broken err -> pure err

    -- ∩: in a and in b: b is asked only when the value is in a, and the operand it is outside
    -- is the step the trail takes, its rules the ones stated
    R.Inter a b -> inType a >>= \case
        In                      -> inType b >>= \case
                                       In                      -> pure evaluatedVal
                                       Out below found stated  -> notIn (Q.Step typePos Q.Whole b : below) found stated
                                       Broken err              -> pure err
        Out below found stated  -> notIn (Q.Step typePos Q.Whole a : below) found stated
        Broken err              -> pure err

    -- ∖: in a and not in b: it holds only when b answers that the value is outside it. In b,
    -- the value failed nothing below, so the trail stops at the difference
    R.Minus a b -> inType a >>= \case
        In                      -> inType b >>= \case
                                       In         -> notIn [] Nothing mempty
                                       Out {}     -> pure evaluatedVal
                                       Broken err -> pure err
        Out below found stated  -> notIn (Q.Step typePos Q.Whole a : below) found stated
        Broken err              -> pure err

    -- (array p): an array whose every element is in p: the elements are asked in order, and
    -- the first outside is named
    R.ArrayOf element
        -> case L.asArray evaluatedVal of
               Nothing    -> notIn [] Nothing mempty
               Just items -> everyElement element (zip [1 :: Int ..] items)

    -- Record k -> p: a record with these keys, each value in its type: the keys are asked in
    -- the order written, and the first missing or outside is named; closed, no other key, the
    -- first the type does not list named after them
    R.RecordOf openness pairs
        -> case L.asRecord evaluatedVal of
               Nothing     -> notIn [] Nothing mempty
               Just fields -> everyKey fields pairs >>= \case
                   err@(EvalError _) -> pure err
                   inIt              -> case (openness, [ key | (key, _) <- fields, key `notElem` map fst pairs ]) of
                       (R.Closed, extra : _) -> failRefinement ty ("a record with " <> extra)
                                                               [Q.Step typePos (Q.Extra extra) ty] Nothing mempty
                       _openOrNoOther        -> pure inIt

    -- <k ↦ p>: a record whose value at k is in p, checked as a record type of that one key;
    -- with a position, an array whose element there is in p, counted from 0
    R.At (R.KeyAt key) keyType
        -> case L.asRecord evaluatedVal of
               Nothing     -> notIn [] Nothing mempty
               Just fields -> everyKey fields [(key, keyType)]

    R.At (R.PositionAt i) elementType
        -> case L.asArray evaluatedVal of
               Nothing -> notIn [] Nothing mempty
               Just items
                   | i < length items -> everyElement elementType [(i + 1, items !! i)]
                   | otherwise        -> failRefinement ty
                                             ("an array of " <> T.pack (show (length items)) <> " elements")
                                             [] Nothing mempty

    -- ?x: a value in its type, the name bound where the type is checked, never part of the check
    R.Bind _ bound
        -> checkValue ev role bound typePos pos evaluatedVal

    -- "Person", 3, true: the one value written, compared as eq compares
    R.Is written
        -> case (written, evaluatedVal) of
               (R.IsText    s, Primitive (I.String v))  | s == v -> pure evaluatedVal
               (R.IsNumber  n, Primitive (I.Number v))  | n == v -> pure evaluatedVal
               (R.IsBoolean b, Primitive (I.Boolean v)) | b == v -> pure evaluatedVal
               _otherValue                                       -> notIn [] Nothing mempty

    -- (gt 1600): a relation given all but its subject
    R.Applied name args
        -> checkApplied ev role ty typePos pos name args evaluatedVal

    where
    -- A value named as a type that is no singleton: only a text, a number or a boolean is one
    noSingleton name value =
        lexicalError ("'" <> valueName name <> "' is " <> aValue value <> ", which is no singleton type.")
        & withBlurb "A value is a type of one value only when it is a text, a number or a boolean."
        & OuroError typePos
        & EvalError

    -- What the value's check against a part of the type answered
    inType :: R.Type -> EvalM Answer
    inType part = inTypeOf part evaluatedVal

    -- The same, of another value: an element of an array, or a record's value at a key. Outside,
    -- it keeps the trail below the part, so the whole type's failure can continue it; any other
    -- error stays that error, a refinement broken inside its body among them, so a broken
    -- refinement inside a union is never taken for a value outside it
    inTypeOf :: R.Type -> L.Expr -> EvalM Answer
    inTypeOf part value = checkRefinement ev role part typePos pos value <&> answerOf

    -- A value outside a compound type is reported against the whole of it, with the trail
    -- down to the part that failed, what was found there and the rules it crossed
    notIn :: [Q.Step] -> Maybe Text -> Q.Rules -> EvalM L.Expr
    notIn below found stated = failRefinement ty (refinementOf evaluatedVal) below found stated

    -- Each element in the element type, in order, stopping at the first outside it; an element
    -- that is an error, or an error inside an element's check, stays that error
    everyElement :: R.Type -> [(Int, L.Expr)] -> EvalM L.Expr
    everyElement element = \case
        []               -> pure evaluatedVal
        (i, item) : rest -> case item of
            err@(EvalError _) -> pure err
            _value            -> inTypeOf element item >>= \case
                In                     -> everyElement element rest
                Out below found stated -> failRefinement ty ("an array whose element " <> T.pack (show i) <> " is "
                                                             <> refinementOf item)
                                                         (Q.Step typePos (Q.Element i) element : below) found stated
                Broken err             -> pure err

    -- Each written key present, and its value in the key's type, in order, stopping at the
    -- first missing or outside; a value that is an error, or an error inside a key's check,
    -- stays that error
    everyKey :: [(Text, L.Expr)] -> [(Text, R.Type)] -> EvalM L.Expr
    everyKey fields = \case
        []
            -> pure evaluatedVal

        (key, keyType) : rest
            -> case lookup key fields of
                   Nothing    -> failRefinement ty ("a record without " <> key) [Q.Step typePos (Q.Missing key) keyType]
                                                Nothing mempty
                   Just err@(EvalError _) -> pure err
                   Just value -> inTypeOf keyType value >>= \case
                       In                     -> everyKey fields rest
                       Out below found stated -> failRefinement ty
                                                     ("a record whose " <> key <> " is " <> refinementOf value)
                                                     (Q.Step typePos (Q.Key key) keyType : below) found stated
                       Broken err             -> pure err

    -- A value outside the type it is checked against, at the value, with the trail below it, what
    -- was found where it ends, and the rules it crossed on the way, stated as its blurb
    failRefinement :: R.Type -> Text -> [Q.Step] -> Maybe Text -> Q.Rules -> EvalM L.Expr
    failRefinement required actual below found stated =
        pure (refinementFailure pos ((failureOf role required typePos evaluatedVal actual Nothing)
                                         { Q.trail = below, Q.found = found, Q.stated = stated })
                                (Q.renderRules stated))


-- A refinement defined in Ouro, titled: the value has it if it is in the refinement's domain,
-- the type its subject is declared with, and the refinement, run on it, answers true. The domain
-- is checked first, here, so that a value outside it is a value outside the refinement, the
-- refinement's first argument failing, which a question answers with false; only then is the
-- refinement run. A false answer is the value outside it, with the refinement's doc as the rule.
-- Any error running it stays the error; a failed requirement inside its body comes out with the
-- body as a step of its trail, so it is never taken for the value outside the refinement.
--
-- A refinement whose body only asks a type of its subject, <x ∈ T>, is not run: the value is
-- checked against T directly, which answers as the body would, and outside it the failure keeps
-- the trail down through T, the type it asks as its first step.
--
-- Given arguments, (vector number 3), each is checked against its parameter's type first, so an
-- argument that cannot be given is the error, never a domain it puts in place that nothing is in;
-- then each is put in place in the domain and the type asked, and bound when it is run. The
-- refinement is named as applied.
checkDefined :: Evaluator -> Q.Role -> SourcePos -> SourcePos -> Text -> [R.Type] -> L.Expr -> EvalM L.Expr
checkDefined ev role typePos pos name arguments v = outsideSlot ev typePos name arguments >>= \case
    Just err -> pure err
    Nothing  -> domainOf ev name arguments >>= \case
        Just (domainPos, domain) -> checkRefinement ev (Q.ArgumentOf (Q.Defined name) 1) domain domainPos pos v
                                    >>= \case
                                        err@(EvalError _) -> pure err
                                        _inDomain         -> answer
        Nothing                  -> answer

    where
    answer = askedTypeOf ev name arguments >>= \case
        Just (askedPos, asked, doc) -> checkRefinement ev role asked askedPos pos v <&> asking askedPos asked doc
        Nothing                     -> run

    -- The value against the type the refinement asks: outside it, the refinement's own failure,
    -- its trail continued through the type; an error checking it, an error inside the body
    asking askedPos asked doc = \case
        EvalError (OuroError _ ctx) | isOutside ctx
            -> let (below, found) = outsideOf ctx
               in outside doc (Q.Step askedPos (Q.Asks name) asked : below) found (statedIn ctx)

        err@(EvalError _)
            -> throughStep (Q.Step typePos (Q.Body name) refinement) err

        _inAsked
            -> v

    run = runDefined ev typePos name arguments v <&> \case
        Right (True, _)    -> v
        Right (False, doc) -> outside doc [] Nothing mempty
        Left err           -> throughStep (Q.Step typePos (Q.Body name) refinement) err

    -- Outside: its own rule, if it has a doc, before the rules the value crossed below it
    outside doc below found inner =
        let stated = foldMap (\text -> Q.Rules [Q.RefinementRule refinement text]) doc <> inner
        in refinementFailure pos ((failureOf role refinement typePos v given doc)
                                      { Q.trail = below, Q.found = found, Q.stated = stated })
                             (case stated of
                                  Q.Rules [] -> undocumented
                                  _rules     -> Q.renderRules stated)

    refinement = case arguments of
                     []       -> R.Named (R.RDefined name)
                     _applied -> R.Applied name arguments
    given      = aValue v

    undocumented = typeName name <> " has no doc, so the rule it asserts cannot be shown. "
                <> "Perhaps write one, the first line of its body: doc \"...\"."


-- A built-in relation given all but its subject, (gt 1600): the value is first in the relation's
-- domain, its first parameter's type, so a value outside it is outside the relation, which a
-- question answers with false; then the relation is run on it and the values given, each
-- argument a value written, its singleton. size's argument is a type of lengths, which the
-- array's length is asked. Outside, the failure is the relation's own, its rule the doc. A name
-- no built-in relation has is reported by the analysis.
--
-- A refinement defined in Ouro, (vector number 3), comes before a built-in of its name, and is
-- checked as a refinement by its name is, given its arguments. Either way, a name an argument
-- writes is what it is bound to where the type is written: a refinement's own argument, or a
-- constant, (size n), (gt cutoff), so a value a refinement is given is passed on as its singleton.
checkApplied :: Evaluator -> Q.Role -> R.Type -> SourcePos -> SourcePos -> Text -> [R.Type] -> L.Expr -> EvalM L.Expr
checkApplied ev role _ typePos pos name written v = do
    bound    <- traverse (boundHere ev typePos) written
    defined  <- definedAt ev name
    imported <- case M.splitQualified name of
                    Just _  -> boundValue ev typePos name
                    Nothing -> pure Nothing
    case (sequence bound, defined, Map.lookup name builtinSignatures) of
        -- A name bound to an error, an earlier argument refused: that refusal, the one error
        (Left err, _, _)
            -> pure err

        -- A refinement another module gives, vector/Vector Number 3: asked where it is defined,
        -- its name that module's, its arguments as they are bound here, the calls being made kept
        (Right args, _, _)
            | Just (FunctionClosure definedIn M.Refinement (given, _) _ _ _) <- imported
            -> local (\here -> definedIn & L.callStack .~ (here ^. L.callStack))
                     (checkDefined ev role typePos pos given args v)

        (Right args, True, _)
            -> checkDefined ev role typePos pos name args v

        (Right args, False, Just (Signature ((_, domain) : _) _ _ _ (Just rule)))
            -> checkRefinement ev role domain typePos pos v <&> answerOf >>= \case
                   In         -> related args rule
                   Out {}     -> pure (outside args rule)
                   Broken err -> pure err

        (Right _, False, _notARelation)
            -> pure (EvalError (OuroError typePos (unknownRefinement name [])))

    where
    related args rule = case (name, args) of
        ("size", [lengths])
            -> case L.asArray v of
                   Just items -> lengthOf items <&> answerOf <&> \case
                                     In         -> v
                                     Out {}     -> outside args rule
                                     Broken err -> err
                   Nothing    -> pure (outside args rule)
            where
            lengthOf items = checkRefinement ev role lengths typePos pos (Primitive (I.Number (fromIntegral (length items))))

        _valuesGiven
            -> fmap sequence (traverse valueGiven args) >>= \case
                   -- An argument refused, an assertion in it among them: an error inside the type,
                   -- given to the relation at its place, never the answer that the value is outside
                   Just values
                       | (place, err) : _ <- [ (place, err) | (place, err@(EvalError _)) <- zip [2 ..] values ]
                       -> pure (throughStep (Q.Step typePos (Q.Given name place) (R.Applied name args)) err)
                       | otherwise
                       -> runRelation ev typePos name (v : values) <&> \case
                              Primitive (I.Boolean True)  -> v
                              Primitive (I.Boolean False) -> outside args rule
                              err@(EvalError _)           -> err
                              _notAnAnswer                -> outside args rule
                   Nothing
                       -> pure (EvalError (OuroError typePos (lexicalError
                              ("A relation's argument in a type is a value written: " <> typeName name <> " 1600."))))

    -- A value written as an argument, its singleton's value; or one computed, Gt (limit + 1), a
    -- built-in applied to values, its names already put in place, run: the type is pure, so its
    -- value is the one it always is, an error among them, which is then the check's
    valueGiven = \case
        R.Is value        -> pure (Just (singletonValue value))
        R.Applied f fargs -> fmap sequence (traverse valueGiven fargs) >>= \case
                                 Just values -> Just <$> runRelation ev typePos f values
                                 Nothing     -> pure Nothing

        -- A value asserted, Gt (3 :: Number): the value, required to be in the type asserted, a
        -- type error at the argument if it is not
        R.Inter one other
            | givesValue one   -> asserted one other
            | givesValue other -> asserted other one

        _notAValue        -> pure Nothing

    -- The value given, required in the type asserted of it; the meet's two sides in either order,
    -- as a type's normal form may write them
    asserted given ty = valueGiven given >>= \case
        Just value -> Just <$> checkValue ev Q.Assertion ty typePos typePos value
        Nothing    -> pure Nothing

    -- A value written, or a built-in computing one, Gt (limit + 1); never a relation, a type
    givesValue = \case
        R.Is _         -> True
        R.Applied f _  -> maybe True (isNothing . signatureRelation) (Map.lookup f builtinSignatures)
        _notOne        -> False

    -- Outside, the relation as it was given its values, (gt 9) for (gt n): the type checked
    outside args rule =
        refinementFailure pos (failureOf role (R.Applied name args) typePos v (aValue v) (Just rule))
                          (typeName name <> ": " <> rule)


-- A type given as an argument with each name it writes put in place by what the name is bound to
-- where the type is written: a type a refinement was given, the refinement a closure is, or a
-- value, as its singleton. A name nothing binds is a refinement's, kept; a name bound to an
-- error, an argument before it refused, is that error.
boundHere :: Evaluator -> SourcePos -> R.Type -> EvalM (Either L.Expr R.Type)
boundHere ev typePos ty = do
    bound <- traverse (\name -> fmap ((,) name) <$> boundTo name) (R.definedNames ty)
    pure $ case [ err | Just (_, Left err) <- bound ] of
        err : _ -> Left err
        []      -> Right (R.substitute (Map.fromList [ (name, found) | Just (name, Right found) <- bound ]) ty)
    where
    boundTo name = boundValue ev typePos name <&> \case
        Just err@(EvalError _)                                 -> Just (Left err)
        Just (TypeValue given)                                 -> Just (Right given)
        Just (FunctionClosure _ M.Refinement (given, _) _ _ _) -> Just (Right (R.Named (R.RDefined given)))
        Just value                                             -> Right . R.Is <$> singletonOf value
        Nothing                                                -> Nothing


-- A type with each name bound to a value where it is written put in place as that value's
-- singleton, Gt 1863 for Gt begun, for a failure to show; a refinement's name, a type given as an
-- argument and a name bound to nothing or to an error are kept as written
valuesInPlace :: Evaluator -> SourcePos -> R.Type -> EvalM R.Type
valuesInPlace ev typePos ty = do
    bound <- traverse (\name -> fmap ((,) name) <$> valueOf name) (R.definedNames ty)
    pure (R.substitute (Map.fromList [ found | Just found <- bound ]) ty)
    where
    valueOf name = boundValue ev typePos name <&> \case
        Just (EvalError _)                -> Nothing
        Just (TypeValue _)                -> Nothing
        Just (FunctionClosure {})         -> Nothing
        Just value                        -> R.Is <$> singletonOf value
        Nothing                           -> Nothing


-- A value as a type writes it: a text, a number or a boolean; Nothing for any other
singletonOf :: L.Expr -> Maybe R.Singleton
singletonOf = \case
    Primitive (I.String  s) -> Just (R.IsText s)
    Primitive (I.Number  n) -> Just (R.IsNumber n)
    Primitive (I.Boolean b) -> Just (R.IsBoolean b)
    _notWritable            -> Nothing


-- A value outside a requirement, at the value: the failure as data, the text the printer shows
-- read off it, and how to put it right
-- The values a type's binders name, read off a value already found to be in the type, so every
-- part a binder names is there: the value itself at ?x, the value at a maplet type's key or
-- position, each of a record type's. Only binders that name one value are read (see
-- 'R.binderNames').
bindersOf :: R.Type -> L.Expr -> [(Text, L.Expr)]
bindersOf ty value = case ty of
    R.Bind name t           -> (name, value) : bindersOf t value
    R.At (R.KeyAt key) t    -> foldMap (bindersOf t) (L.asRecord value >>= lookup key)
    R.At (R.PositionAt i) t -> foldMap (bindersOf t) (foldMap (take 1 . drop i) (L.asArray value))
    R.RecordOf _ pairs      -> concat [ foldMap (bindersOf t) (L.asRecord value >>= lookup key) | (key, t) <- pairs ]
    R.Inter a b             -> bindersOf a value <> bindersOf b value
    R.Minus a _             -> bindersOf a value
    _namesNone              -> []


refinementFailure :: SourcePos -> Q.Failure -> Text -> L.Expr
refinementFailure pos failure blurb =
    requirementFailed failure
    & (case T.null blurb of
           True  -> id
           False -> withBlurb blurb)
    & OuroError pos
    & EvalError


-- The failure of a requirement where it is checked: the role it was required in, the type,
-- where it is written, the value, its sketch and the refinement's doc. A value with a singleton,
-- a text, a number or a boolean, is shown as itself, 5, with the sketch beside it when it says
-- more than the value's kind, "1503", a text that is not a date; any other by its sketch alone.
-- The trail is filled in as the failure comes back out of the checks around it.
failureOf :: Q.Role -> R.Type -> SourcePos -> L.Expr -> Text -> Maybe Text -> Q.Failure
failureOf role required at value given doc = Q.Failure
    { Q.required   = required
    , Q.requiredAt = at
    , Q.given      = given
    , Q.givenKind  = kindOf value
    , Q.role       = role
    , Q.trail      = []
    , Q.found      = Nothing
    , Q.rule       = doc
    , Q.stated     = mempty
    , Q.givenValue = shown <$> singletonOf value
    , Q.conservation = Nothing
    }
    where
    shown written = case given `elem` [aValue value, refinementOf value] of
        True  -> R.renderType (R.Is written)
        False -> R.renderType (R.Is written) <> ", " <> given


-- What the check of one part of a type answered: in it; outside it, with the trail below the
-- part and the rules it crossed; or broken, the check itself an error, which stays that error
data Answer
    = In
    | Out [Q.Step] (Maybe Text) Q.Rules
    | Broken L.Expr


-- What a part's check answered, read off its result: outside it, with the trail below the part
-- and what was found where it ends; an error, broken; any value, in it
answerOf :: L.Expr -> Answer
answerOf = \case
    EvalError (OuroError _ ctx) | isOutside ctx
        -> let (below, found) = outsideOf ctx
           in Out below found (statedIn ctx)

    err@(EvalError _)
        -> Broken err

    _passed
        -> In


-- The trail of a value outside a type, and what was found where it ends: the innermost failure's
-- own finding, or, at the bottom of the trail, its sketch of the value
outsideOf :: ErrorContext -> ([Q.Step], Maybe Text)
outsideOf ctx = case failureIn ctx of
    Just failure -> (Q.trail failure, Just (fromMaybe (Q.given failure) (Q.found failure)))
    Nothing      -> ([], Nothing)


-- The rules a value outside a type crossed on its way out, outermost first; none for any other error
statedIn :: ErrorContext -> Q.Rules
statedIn = foldMap Q.stated . failureIn


-- The requirement's failure an error carries, under any blurbs written on it; Nothing for any
-- other error
failureIn :: ErrorContext -> Maybe Q.Failure
failureIn = \case
    Typing (RefinementFailed _ _ failure) -> Just failure
    AnnotatedContext _ ctx                -> failureIn ctx
    _otherError                           -> Nothing


-- An error with a step put in front of its failure's trail, the boundary it came out through;
-- any other error unchanged
throughStep :: Q.Step -> L.Expr -> L.Expr
throughStep step = \case
    EvalError (OuroError at ctx) -> EvalError (OuroError at (onFailure ctx))
    other                        -> other

    where
    onFailure = \case
        Typing (RefinementFailed expected actual failure)
            -> Typing (RefinementFailed expected actual (failure { Q.trail = step : Q.trail failure }))

        AnnotatedContext blurb ctx
            -> AnnotatedContext blurb (onFailure ctx)

        other
            -> other


-- An error whose failure is explained by a conservation, what a conserving call's result was
-- outside and who broke it; any other error unchanged
withConservation :: Text -> L.Expr -> L.Expr
withConservation why = \case
    EvalError (OuroError at ctx) -> EvalError (OuroError at (onFailure ctx))
    other                        -> other

    where
    onFailure = \case
        Typing (RefinementFailed expected actual failure)
            -> Typing (RefinementFailed expected actual (failure { Q.conservation = Just why }))

        AnnotatedContext blurb ctx
            -> AnnotatedContext blurb (onFailure ctx)

        other
            -> other


-- Why a value is outside a built-in refinement, as what it is and how to put it right, or
-- Nothing when it is in it: a kind by the value's shape, line by its characters, uri and date by
-- parsing a text, which passes on as itself, never converted. A refinement defined in Ouro is
-- asked by calling it, never here.
-- Whether a value written in a type is in a built-in refinement, decided as a value is checked;
-- Nothing for a refinement defined in Ouro, which only running it decides
singletonInBuiltIn :: R.Refinement -> R.Singleton -> Maybe Bool
singletonInBuiltIn refinement written = case refinement of
    R.RDefined _ -> Nothing
    _builtIn     -> Just (isNothing (builtInProblem refinement (singletonValue written)))


-- The value a type writes, its singleton's one value
singletonValue :: R.Singleton -> L.Expr
singletonValue = \case
    R.IsText    s -> Primitive (I.String s)
    R.IsNumber  n -> Primitive (I.Number n)
    R.IsBoolean b -> Primitive (I.Boolean b)


builtInProblem :: R.Refinement -> L.Expr -> Maybe (Text, Text)
builtInProblem refinement value = case (refinement, value) of
    (R.RLine, Primitive (I.String rawText))
        -> case T.any lineBreak rawText of
               True  -> Just ("a text with a line break", lineBlurb)
               False -> Nothing

    (R.RLine, _)
        -> Just (refinementOf value, lineBlurb)

    (R.RUri, Primitive (I.String rawText))
        -> case mkUri rawText of
               Left _    -> Just ("a text that is not a URI", uriBlurb)
               Right uri -> case URI.uriScheme (uriParsed uri) of
                                Just _  -> Nothing
                                Nothing -> Just ("a text without a URI scheme", uriBlurb)

    (R.RUri, _)
        -> Just (refinementOf value, uriBlurb)

    (R.RDate, Primitive (I.String rawText))
        -> case I.parseDate (T.unpack rawText) of
               Just _  -> Nothing
               Nothing -> Just ("a text that is not a date", dateBlurb)

    (R.RDate, _)
        -> Just (refinementOf value, dateBlurb)

    -- A duration is a magnitude: xsd:duration's leading - is read, but is no duration of Ouro's
    (R.RDuration, Primitive (I.String rawText))
        -> case parseDuration rawText of
               Nothing                    -> Just ("a text that is not a duration", durationBlurb)
               Just d | negative d        -> Just ("a negative duration", durationBlurb)
                      | otherwise         -> Nothing

    (R.RDuration, _)
        -> Just (refinementOf value, durationBlurb)

    -- The whole numbers, finite, and those from 0: a fraction, ∞ or NaN is in no integer
    (R.RInteger, Primitive (I.Number n))
        -> wholeProblem n

    (R.RNatural, Primitive (I.Number n))
        -> case (wholeProblem n, n < 0) of
               (Just problem, _) -> Just problem
               (Nothing, True)   -> Just ("a negative integer", naturalBlurb)
               (Nothing, False)  -> Nothing

    (R.RInteger, _)
        -> Just (refinementOf value, integerBlurb)

    (R.RNatural, _)
        -> Just (refinementOf value, naturalBlurb)

    (kind, _)
        | hasKind kind value -> Nothing
        | otherwise          -> Just (refinementOf value, T.intercalate "\n\n" (filter (not . T.null) [fromMaybe "" (refinementTree kind value), T.strip (typeMismatchHint value)]))


-- Unicode's mandatory line breaks: line feed, vertical tab, form feed, carriage return, next
-- line, line separator and paragraph separator
lineBreak :: Char -> Bool
lineBreak c = c `elem` ['\n', '\v', '\f', '\r', '\x0085', '\x2028', '\x2029']


-- A number that is no integer: a fraction, or no finite number at all
wholeProblem :: Double -> Maybe (Text, Text)
wholeProblem n
    | isNaN n || isInfinite n                   = Just ("a number that is not finite", integerBlurb)
    | fromIntegral (truncate n :: Integer) /= n = Just ("a number with a fraction", integerBlurb)
    | otherwise                                 = Nothing


integerBlurb, naturalBlurb :: Text
integerBlurb = "An integer is a whole number, finite: -1, 0, 42, never 2.5. A count, an index or a width is one."
naturalBlurb = "A natural is a whole number from 0: 0, 1, 2, never -1. A length or a width is one."


lineBlurb, uriBlurb, dateBlurb, durationBlurb :: Text
lineBlurb     = "A line is a text with no line break anywhere: no line feed or carriage return, and none of "
             <> "Unicode's other breaks, the line and paragraph separators among them."
uriBlurb      = "A uri is a text with a scheme, such as \"https://linked.art/example/1\"."
dateBlurb     = "A date is a text in ISO-8601 form, YYYY-MM-DDTHH:mm:ssZ, such as \"1642-01-01T00:00:00Z\"."
durationBlurb = "A duration is a text in xsd:duration form, PnYnMnDTnHnMnS, such as \"P19D\" or \"PT3H\", "
             <> "a magnitude: the direction is the operation's, shift/forward or shift/backward. "
             <> "(days 19) writes one."


-- Whether an error says the value is outside a type, an answer of no, rather than that a check
-- broke: a requirement's failure decided on the value, its trail never inside a refinement's
-- body. A failure inside a body is the refinement broken, and a built-in's operand failing
-- inside one is too. Under any blurbs written on it.
isOutside :: ErrorContext -> Bool
isOutside = \case
    Typing (RefinementFailed _ _ failure) -> not (any (inBody . Q.stepPart) (Q.trail failure))
    AnnotatedContext _ ctx                -> isOutside ctx
    _otherError                           -> False

    where
    inBody = \case
        Q.Body _    -> True
        Q.Given _ _ -> True
        _otherPart  -> False


-- Whether an error is a value lacking a refinement, a requirement's or a built-in operand's,
-- under any blurbs written on it
isRefinementMismatch :: ErrorContext -> Bool
isRefinementMismatch = \case
    Typing RefinementMismatch {} -> True
    Typing RefinementFailed {}   -> True
    AnnotatedContext _ ctx     -> isRefinementMismatch ctx
    _otherError                -> False
