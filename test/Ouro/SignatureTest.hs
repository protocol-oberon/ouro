{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms   #-}

-- The built-ins' signatures, tested: a built-in given arguments of its parameters' types refuses
-- exactly when one of its refusals is broken, and otherwise gives a value of its result type.
-- The arguments are checked where a built-in is called (Engine.primitiveArguments); its result
-- is tested here, the handler called directly.
module Ouro.SignatureTest
( generators
, results
) where

import           Control.Applicative            ((<|>))
import           Control.Monad.Reader           (runReader)
import           Data.List                      (nub)
import qualified Data.Map                       as Map
import qualified Data.Ouro.Internal.Duration    as D
import qualified Data.Ouro.Internal.Expr        as I
import           Data.Ouro.Lisp.Eval.Builtins   (primitiveRegistry)
import           Data.Ouro.Lisp.Eval.Signatures (Refusal (..), Signature (..), builtinSignatures)
import qualified Data.Ouro.Lisp.Eval.Types      as L
import qualified Data.Ouro.Refinement           as R
import           Data.Text                      (Text)
import qualified Data.Text                      as T
import           Data.Time                      (UTCTime (..), toGregorian)
import           Hedgehog
import           Hedgehog.Internal.Property     (PropertyName (..))
import           Ouro.Generators                (genOf, inType)
import           Text.Megaparsec                (initialPos)


-- Every value a generator makes is in its type, or a property over them proves nothing
generators :: Group
generators = Group "Signatures: the generators of each type a signature writes"
    [ (PropertyName (T.unpack ("values of " <> R.renderType ty <> " are in it")), property (forAll (genOf ty) >>= assert . inType ty))
    | ty <- nub (concat [ map snd (signatureParams s) | s <- Map.elems builtinSignatures ]) ]


-- One property for each built-in, named after it. A built-in that never refuses must succeed on
-- some of its runs, or the property would hold of one that always refused.
results :: Group
results = Group "Signatures: each built-in's result is of its result type, or it refuses"
    [ (PropertyName (T.unpack name), resultProperty name signature) | (name, signature) <- Map.toList builtinSignatures ]


resultProperty :: Text -> Signature -> Property
resultProperty name signature = withTests 300 . property $ do
    args <- forAll (traverse (genOf . snd) (signatureParams signature))
    let result = runReader ((primitiveRegistry Map.! name) (initialPos "generated") args) L.emptyEnv
        broken = [ refusal | refusal <- signatureRefusals signature, refuses name refusal args ]
    cover 1 "succeeds" (null broken)
    annotateShow broken
    annotateShow result
    case (result, broken) of
        (L.EvalError _, [])    -> footnote "refused, though it breaks none of its refusals" >> failure
        (L.EvalError _, _ : _) -> success
        (_, _ : _)             -> footnote "succeeded, though it breaks a refusal" >> failure
        (_, [])
            | negativeUnit name args -> success
        (value, [])            -> assert (inType (signatureResult signature) value)


-- Gap 64, open until 0.10.0.0: a unit of a negative amount is "-P2D", outside duration, kept for
-- the old spelling of a shift back, (shift d (days -1)). Releases' "what a version removes"
-- fails from 0.10.0.0 until the units refuse it, and this goes with it.
negativeUnit :: Text -> [L.Expr] -> Bool
negativeUnit name args = case (name `elem` ["years", "months", "days", "hours", "minutes", "seconds"], args) of
    (True, [Number n]) -> n < 0
    _notNegative       -> False


-- Whether arguments break a refusal of the built-in's, as the rule is stated in its signature
refuses :: Text -> Refusal -> [L.Expr] -> Bool
refuses name refusal args = case (refusal, name, args) of
    (DivisionByZero, _, [_, Number 0])                  -> True
    (NotWhole, "slice", [_, start, end])                -> not (whole start && whole end)
    (NotWhole, "pad-start", [_, width, _])              -> not (whole width && atLeast 0 width && countable width)
    (OutsideText, "slice", [Text s, Number a, Number b])
        | whole (Number a) && whole (Number b)          -> let size  = T.length s
                                                               from k = case k < 0 of
                                                                            True  -> size + k
                                                                            False -> k
                                                               (i, j) = (from (round a), from (round b))
                                                           in not (0 <= i && i <= j && j <= size)
    (NotOneCharacter, "pad-start", [_, _, Text fill])   -> T.length fill /= 1
    (EmptyPart, "split", [_, Text separator])           -> T.null separator
    (EmptyPart, "replace-all", [_, Text old, _])        -> T.null old
    (UnequalLengths, _, [xs, ys])                       -> fmap length (L.asArray xs) /= fmap length (L.asArray ys)
    (NoElements, _, [xs])                               -> L.asArray xs == Just []
    (Fraction, _, [Number n])                           -> finite n && not (whole (Number n))
    (NotFinite, _, _)                                   -> any (\case Number n -> not (finite n); _other -> False) args
    (Uncomparable, "unions", [sets])                    -> any hasFunction (concat (maybe [] (map elementsOf) (L.asArray sets)))
    (Uncomparable, "intersections", [sets])             -> any hasFunction (concat (maybe [] (map elementsOf) (L.asArray sets)))
    (Uncomparable, "contains", [Text _, _])             -> False
    (Uncomparable, _, [xs, x])
        | name `elem` ["contains", "array/contains"]     -> any hasFunction (x : elementsOf xs)
    (Uncomparable, _, _)                                -> any hasFunction (concatMap elementsOf args)
    (Unpaired, "+", [a, b])                             -> not (both number a b || both text a b || both array a b)
    (Unpaired, "-", [Number _, Number _])               -> False
    (Unpaired, "-", [Text date, Text by])               -> not (shifts date by)
    (Unpaired, "-", _)                                  -> True
    (Unpaired, "contains", [Text _, x])                 -> not (text x)
    (NotADuration, "shift", [_, Text by])               -> D.parseDuration by == Nothing
    (BeforeYearZero, "+", [Text a, Text b])             -> maybe False (moved D.shiftBy D.Forward) (shiftOf a b <|> shiftOf b a)
    (BeforeYearZero, "-", [Text a, Text b])             -> maybe False (moved D.shiftBy D.Backward) (shiftOf a b)
    (BeforeYearZero, "shift", [Text a, Text b])         -> maybe False (moved D.shiftBy D.Forward) (shiftOf a b)
    (BeforeYearZero, "shift/backward", [Text a, Text b]) -> maybe False (moved D.shiftBy D.Backward) (shiftOf a b)
    (BeforeYearZero, "shift/backward-through", [Text a, Text b])
                                                        -> maybe False (moved D.shiftThrough D.Backward) (shiftOf a b)
    _notBroken                                          -> False
    where
    -- A date and a duration, if two texts read as them, and whether a shift moves the date
    -- before the year 0
    shiftOf date by = (,) <$> I.parseDate (T.unpack date) <*> D.parseDuration by
    moved shift direction (utc, d) = case toGregorian (utctDay (shift direction d utc)) of
        (year, _, _) -> year < 0

    number = \case Number _ -> True; _other -> False
    text   = \case Text _ -> True; _other -> False
    array  = maybe False (const True) . L.asArray
    both p a b = p a && p b

    -- A date and a duration that legacy - reads as a shift back
    shifts date by = I.parseDate (T.unpack date) /= Nothing && D.parseDuration by /= Nothing

    elementsOf = maybe [] id . L.asArray
    hasFunction = \case
        L.PrimitiveOp {}     -> True
        L.FunctionClosure {} -> True
        _notAFunction        -> False


finite :: Double -> Bool
finite n = not (isNaN n || isInfinite n)

whole :: L.Expr -> Bool
whole = \case
    Number n -> finite n && n == fromInteger (round n)
    _other   -> False

-- A whole number small enough to count characters with
countable :: L.Expr -> Bool
countable = \case
    Number n -> n <= fromIntegral (maxBound :: Int)
    _other   -> False

atLeast :: Double -> L.Expr -> Bool
atLeast k = \case
    Number n -> n >= k
    _other   -> False


pattern Number :: Double -> L.Expr
pattern Number n = L.Primitive (I.Number n)

pattern Text :: Text -> L.Expr
pattern Text s = L.Primitive (I.String s)
