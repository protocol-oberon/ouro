{-# LANGUAGE OverloadedStrings #-}

-- Generators of Ouro's values, by type: for each type a signature or an assertion can write
-- with the built-in refinements, values in it. They lean to the values where rules break: 0,
-- negatives, fractions, the infinities and NaN; the empty text and array; line breaks and
-- combining marks; dates before the year 1000. An array may hold a function, which is a value
-- though not data, so that comparing its elements can refuse.
module Ouro.Generators
( genOf
, genData
, inType
) where

import qualified Data.Map                                  as Map
import           Data.Scientific                           (fromFloatDigits)
import           Data.Text                                 (Text)
import qualified Data.Text                                 as T
import           Data.Time                                 (UTCTime (..), fromGregorian, secondsToDiffTime)
import           Hedgehog                                  (Gen)
import qualified Hedgehog.Gen                              as Gen
import qualified Hedgehog.Range                            as Range
import qualified Language.Ouroboros.Internal.Base.Duration as D
import qualified Language.Ouroboros.Internal.Core.Json     as I
import qualified Language.Ouroboros.Internal.Core.Value    as L
import           Language.Ouroboros.Internal.Eval.Builtins (primitiveRegistry)
import           Language.Ouroboros.Internal.Eval.Engine   (evaluator)
import           Language.Ouroboros.Internal.Types         (checkRefinement)
import qualified Language.Ouroboros.Internal.Types         as R
import           Text.Megaparsec                           (initialPos)


-- Values of a type. A type the built-ins' signatures do not write has no generator.
genOf :: R.Type -> Gen L.Expr
genOf = \case
    R.Named refinement -> case refinement of
        R.RNumber   -> number <$> genNumber
        R.RInteger  -> number . fromIntegral <$> Gen.int (Range.linearFrom 0 (-10) 10)
        R.RNatural  -> number . fromIntegral <$> Gen.int (Range.linear 0 10)
        R.RText     -> text <$> genText
        R.RLine     -> text <$> genLine
        R.RDate     -> text <$> genDate
        R.RDuration -> text <$> genDuration
        R.RBoolean  -> L.Primitive . I.Boolean <$> Gen.bool
        R.RRecord   -> genRecord 2
        R.RArray    -> genArray 2
        R.RData     -> genData 2
        R.RDefined v | R.isTypeVariable v -> genData 2
        other       -> error ("Ouro.Generators: no generator for " <> show other)
    -- The records that are data, which every generated record is
    R.Inter (R.Named R.RData) (R.Named R.RRecord) -> genRecord 2
    -- A type and a variable meet in the type, as the variable is value at the boundary
    R.Inter t (R.Named (R.RDefined v)) | R.isTypeVariable v -> genOf t
    R.Union a b        -> Gen.choice [genOf a, genOf b]
    R.ArrayOf element  -> Gen.frequency [ (8, L.Array <$> Gen.list (Range.linear 0 5) (genOf element))
                                        , (1, pure (L.Array [])) ]
    other              -> error ("Ouro.Generators: no generator for " <> show other)


-- Whether a value is in a type, as the checker judges it
inType :: R.Type -> L.Expr -> Bool
inType ty value =
    case L.runEvalM L.emptyEnv (checkRefinement evaluator R.Assertion ty pos pos value) of
        L.EvalError _ -> False
        _inIt         -> True
    where
    pos = initialPos "generated"


-- Numbers: mostly small whole ones, as counts and indexes are, then fractions, large ones, and
-- the values arithmetic can reach that are not finite
genNumber :: Gen Double
genNumber = Gen.frequency
    [ (6, fromIntegral <$> Gen.int (Range.linearFrom 0 (-10) 10))
    , (2, Gen.double (Range.linearFracFrom 0 (-1000) 1000))
    , (1, Gen.element [0, 0.5, -1.5, 1e21, 1e308, -1e308])
    , (1, Gen.element [1 / 0, -1 / 0, 0 / 0])
    ]

-- Texts: short, so that a slice's indexes and a fill of one character are often right; now and
-- then a date or a duration, which legacy + and - read
genText :: Gen Text
genText = Gen.frequency
    [ (8, Gen.text (Range.linear 0 6) (Gen.frequency [(9, lineCharacter), (1, Gen.element lineBreaks)]))
    , (1, genDate)
    , (1, genDuration)
    ]

-- Lines: texts without a line break
genLine :: Gen Text
genLine = Gen.frequency
    [ (8, Gen.text (Range.linear 0 6) lineCharacter)
    , (1, genDate)
    , (1, genDuration)
    ]

-- A character of a line: mostly letters and digits, then punctuation, a combining mark, and any
-- character that is no line break
lineCharacter :: Gen Char
lineCharacter = Gen.frequency
    [ (6, Gen.alphaNum)
    , (2, Gen.element [' ', '-', ',', '.', '\x0301'])
    , (1, Gen.filter (`notElem` lineBreaks) Gen.unicode)
    ]

lineBreaks :: [Char]
lineBreaks = ['\n', '\v', '\f', '\r', '\x0085', '\x2028', '\x2029']

-- Dates, as Ouro writes them, from the year 1 to 9999, before 1000 among them
genDate :: Gen Text
genDate = do
    year    <- Gen.frequency [ (1, Gen.integral (Range.linear 1 999))
                             , (4, Gen.integral (Range.linear 1000 9999)) ]
    month   <- Gen.int (Range.linear 1 12)
    day     <- Gen.int (Range.linear 1 28)
    seconds <- Gen.integral (Range.linear 0 86399)
    pure (I.renderDate (UTCTime (fromGregorian year month day) (secondsToDiffTime seconds)))

-- Durations, magnitudes of one to three units, whole but for seconds
genDuration :: Gen Text
genDuration = do
    parts <- Gen.list (Range.linear 1 3) part
    pure (D.renderDuration (foldr1 D.addDurations parts))
    where
    part = do
        unit   <- Gen.enumBounded
        amount <- case unit of
                      D.Seconds -> Gen.element [0, 1, 30, 1.5, 59.25]
                      _whole    -> fromIntegral <$> Gen.int (Range.linear 0 40)
        case D.unitDuration unit (fromFloatDigits (amount :: Double)) of
            Right d  -> pure d
            Left why -> error ("Ouro.Generators: " <> T.unpack why)

-- Data: a text, a number, a boolean, a record or an array, the last two smaller at each depth
genData :: Int -> Gen L.Expr
genData depth = Gen.frequency $
    [ (3, text <$> genText)
    , (3, number <$> genNumber)
    , (1, L.Primitive . I.Boolean <$> Gen.bool)
    ]
    <> case depth of
           0 -> []
           _ -> [(1, genRecord (depth - 1)), (1, genDataArray (depth - 1))]

-- Arrays of data alone, as data holds them: never a function
genDataArray :: Int -> Gen L.Expr
genDataArray depth = Gen.frequency
    [ (8, L.Array <$> Gen.list (Range.linear 0 5) (genData depth))
    , (1, pure (L.Array []))
    ]

-- Records, with a few keys
genRecord :: Int -> Gen L.Expr
genRecord depth = Gen.frequency
    [ (6, do keys <- Gen.subsequence ["a", "b", "label", "id"]
             L.Record <$> traverse (\k -> (,) k <$> genData depth) keys)
    , (1, pure (L.Record []))
    ]

-- Arrays, whose elements are data and now and then a function
genArray :: Int -> Gen L.Expr
genArray depth = Gen.frequency
    [ (8, L.Array <$> Gen.list (Range.linear 0 5) element)
    , (1, pure (L.Array []))
    ]
    where
    element  = Gen.frequency [(12, genData depth), (1, pure function)]
    function = L.PrimitiveOp "not" (primitiveRegistry Map.! "not")


number :: Double -> L.Expr
number = L.Primitive . I.Number

text :: Text -> L.Expr
text = L.Primitive . I.String
