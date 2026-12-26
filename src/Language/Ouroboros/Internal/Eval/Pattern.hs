{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

{-|
Description : A value matched against a pattern, and why it does not match
Stability   : internal
-}
module Language.Ouroboros.Internal.Eval.Pattern
( Bindings
, Mismatch (..)
, Why (..)
, matchPattern
, mismatchError
) where

import           Data.Function                                  ((&))
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Language.Ouroboros.Internal.Core.Error         (OuroError (..))
import qualified Language.Ouroboros.Internal.Core.Json          as I
import qualified Language.Ouroboros.Internal.Core.Tree          as S
import           Language.Ouroboros.Internal.Core.Value         (EvalM, Expr (..), humanReadableType)
import qualified Language.Ouroboros.Internal.Core.Value         as L
import           Language.Ouroboros.Internal.Diagnostic.Message (malformedPattern, missingPathKey, typeMismatch,
                                                                 withBlurb)
import           Language.Ouroboros.Internal.Syntax.Forms       (holeName, isRestHole)
import           Text.Megaparsec                                (SourcePos)


type Bindings = [(Text, L.Expr)]

-- Left: the pattern itself is malformed. Right (Left _): the value does not match, and why.
type MatchResult = Either OuroError (Either Mismatch Bindings)


-- Why a value does not match a pattern, at the first place it does not: the keys and the
-- positions down to that place, outermost first, as a path is written
data Mismatch = Mismatch
    { mismatchAt  :: [Text]
    , mismatchWhy :: Why
    }
    deriving (Show, Eq)

data Why
    = MissingKey Text [Text]   -- The key the pattern needs, and the keys the record has
    | NotARecord L.Expr        -- A record pattern given another value
    | NotAnArray L.Expr        -- An array pattern given another value
    | WrongLength Int Bool Int -- The elements the pattern takes, whether more may follow, and those given
    | NotEqual L.Expr L.Expr   -- The value the pattern writes, and the one given
    deriving (Show, Eq)


-- matchPattern.
--
-- Matches an evaluated value against a pattern written in Ouro's own construction syntax:
--
--   * Record patterns  (:key pattern ... ?..rest)  match by key, in any order. Attribute pairs the
--     pattern does not mention are allowed, and '?..rest' binds them as a Record.
--   * Array patterns   (pattern ... ?..rest)       match by position; '?..rest' must come last
--     and binds the remaining elements as an Array.
--   * Holes            ?  matches anything,  ?name  binds the value.
--   * Anything else (literals, symbols, function calls) is evaluated and compared by value,
--     so '((+ 2 4) ?x)' and '(6 ?x)' are the same pattern.
matchPattern
    :: (S.Expr -> EvalM L.Expr)    -- Evaluates the non-pattern parts of a pattern
    -> S.Expr
    -> L.Expr
    -> EvalM MatchResult
matchPattern evaluator pattern value =
    case pattern of
        S.Hole _ name
            -> matched (bindHole name value)

        S.Form pos elems
            | any S.isAttrForm elems     -> matchRecord pos elems value
            | S.Symbol _ _ : _ <- elems  -> byValue      -- a function call, not an array
            | otherwise                  -> matchArray elems value

        _valueExpr
            -> byValue

    where
    byValue
        | S.containsHole pattern
            = malformed (S.exprPos pattern)
                        ( "A '?' hole cannot appear inside a function call or type assertion. "
                       <> "Holes can only stand in for Record values or Array elements." )
        | otherwise
            = do
              expected <- evaluator pattern
              pure $ case expected of
                         EvalError err -> Left err
                         _value        -> Right (case expected == value of
                                                     True  -> Right []
                                                     False -> Left (Mismatch [] (NotEqual expected value)))

    matchArray :: [S.Expr] -> L.Expr -> EvalM MatchResult
    matchArray elems given =
        case (misplacedRest, L.asArray given) of
            (Just hPos, _)      -> malformed hPos "A '?..rest' hole must be the last element of an Array pattern."
            (Nothing, Nothing)  -> noMatch (NotAnArray given)
            (Nothing, Just xs)
                | lengthFits xs -> elements (zip [0 :: Int ..] elems) xs
                | otherwise     -> noMatch (WrongLength (length fixed) (not (null rests)) (length xs))
        where
        (fixed, rests) = (filter (not . isRest) elems, filter isRest elems)
        lengthFits xs  = case rests of
                             [] -> length xs == length fixed
                             _  -> length xs >= length fixed
        misplacedRest  = case reverse elems of
                             _ : before -> case [ hPos | S.Hole hPos name <- before, isRestHole name ] of
                                               hPos : _ -> Just hPos
                                               []       -> Nothing
                             []         -> Nothing

    -- The lengths fit, so each element has its pattern, the rest hole taking what is left
    elements :: [(Int, S.Expr)] -> [L.Expr] -> EvalM MatchResult
    elements ps xs =
        case (ps, xs) of
            ([(_, S.Hole _ name)], rest)
                | isRestHole name           -> matched (bindHole name (Array rest))
            ((i, p) : ps', x : xs')         -> within (T.pack (show i)) (matchPattern evaluator p x) `andThen` elements ps' xs'
            _bothEnded                      -> matched []

    matchRecord :: SourcePos -> [S.Expr] -> L.Expr -> EvalM MatchResult
    matchRecord pos elems = \case
        Record pairs         -> attrs pairs
        notARecord           -> noMatch (NotARecord notARecord)
        where
        keyed = [ (key, p) | S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str key), p] <- elems ]
        rests = [ name     | S.Hole _ name <- elems, isRestHole name ]

        strays = [ e | e <- elems, not (isKeyed e), not (isRest e) ]
        isKeyed = \case
                   S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str _), _] -> True
                   _other                                                   -> False

        attrs pairs =
            case (strays, rests) of
                (stray : _, _)
                    -> malformed (S.exprPos stray)
                                 "Record patterns can only contain ':key pattern' entries and one '?..rest' hole."
                (_, _ : _ : _)
                    -> malformed pos
                                 "A Record pattern can contain at most one '?..rest' hole."
                _valid
                    -> let unmentioned = [ (k, v) | (k, v) <- pairs, k `notElem` map fst keyed ]
                           restBinding = concat [ bindHole name (Record unmentioned) | name <- rests ]
                           attr (key, p) = case lookup key pairs of
                                                Just v  -> within key (matchPattern evaluator p v)
                                                Nothing -> noMatch (MissingKey key (map fst pairs))
                       in foldr (andThen . attr) (matched restBinding) keyed

    isRest = \case
              S.Hole _ name -> isRestHole name
              _other        -> False


-- Runs the second match only when the first one succeeded, collecting both sets of bindings
andThen :: EvalM MatchResult -> EvalM MatchResult -> EvalM MatchResult
andThen first second =
    first >>= \case
        Right (Right bindings) -> (fmap . fmap . fmap) (bindings <>) second
        stop                   -> pure stop


-- A mismatch inside a key's value or an element, the key or the position put before its place
within :: Text -> EvalM MatchResult -> EvalM MatchResult
within step = fmap $ \case
    Right (Left (Mismatch at why)) -> Right (Left (Mismatch (step : at) why))
    other                          -> other


-- A hole binds the value it matches to its name, if it has one (see 'holeName')
bindHole :: Text -> L.Expr -> Bindings
bindHole hole value = [ (name, value) | Just name <- [holeName hole] ]

matched :: Bindings -> EvalM MatchResult
matched = pure . Right . Right

noMatch :: Why -> EvalM MatchResult
noMatch = pure . Right . Left . Mismatch []

-- mismatchError.
--
-- An argument that does not match its parameter's pattern, as the call reports it, at the
-- argument: a missing key as get reported one, with the keys the record has, and any other
-- mismatch as the shape the pattern needs, each with the place it was found
mismatchError :: Text -> SourcePos -> Mismatch -> OuroError
mismatchError name pos (Mismatch at why) =
    OuroError pos $ case why of
        MissingKey key keys
            -> missingPathKey key keys
               & withBlurb (needs ("'" <> key <> "'"))
        NotARecord value
            -> typeMismatch "a record" (humanReadableType value)
               & withBlurb (needs "a record")
        NotAnArray value
            -> typeMismatch "an array" (humanReadableType value)
               & withBlurb (needs "an array")
        WrongLength wanted more given
            -> typeMismatch (elementCount wanted more) (elementCount given False)
               & withBlurb (needs (elementCount wanted more))
        NotEqual written given
            -> typeMismatch (writtenAs written) (writtenAs given)
               & withBlurb (needs (writtenAs written))
    where
    needs what = "The function '" <> name <> "' takes this argument apart with a pattern, which needs " <> what
                 <> place <> "."
    place = case at of
                [] -> ""
                _  -> " at " <> T.intercalate " → " at

    elementCount n more = "an array of " <> T.pack (show n) <> orMore <> " element" <> plural
        where
        orMore = case more of
                     True  -> " or more"
                     False -> ""
        plural = case (n, more) of
                     (1, False) -> ""
                     _many      -> "s"

    -- A text, number or boolean as it is written in Ouro; any other value by its kind
    writtenAs = \case
        Primitive (I.String s)  -> "\"" <> s <> "\""
        Primitive (I.Number n)  -> I.renderNumber n
        Primitive (I.Boolean b) -> case b of
                                       True  -> "true"
                                       False -> "false"
        other                   -> humanReadableType other


malformed :: SourcePos -> Text -> EvalM MatchResult
malformed pos explanation =
    malformedPattern
    & withBlurb explanation
    & OuroError pos
    & Left
    & pure
