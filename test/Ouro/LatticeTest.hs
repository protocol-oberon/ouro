{-# LANGUAGE GADTs #-}

module Ouro.LatticeTest
( soundness
, checks
, substitution
) where

import           Control.Monad.Reader                      (runReader)
import qualified Data.Map.Strict                           as Map
import           Data.Text                                 (Text)
import           Hedgehog
import qualified Hedgehog.Gen                              as Gen
import qualified Hedgehog.Range                            as Range
import qualified Language.Ouroboros.Internal.Core.Json     as I
import qualified Language.Ouroboros.Internal.Core.Value    as L
import           Language.Ouroboros.Internal.Eval.Builtins (primitiveRegistry)
import qualified Language.Ouroboros.Internal.Eval.Check    as R
import qualified Language.Ouroboros.Internal.Types         as R
import           Ouro.Generators                           (genData, inType)
import           Text.Megaparsec                           (initialPos)
import           Utils                                     (compilesToJSON, compilesWithoutWarnings, failsWith,
                                                            warnsWith, warnsWithout)


-- What the lattice decides is decided from what is written, and must never be wrong, only
-- incomplete: a type it calls empty holds no value, a type it finds within another is, and a
-- simplified type holds the same values as the type written. Each is checked against the
-- checker itself, on generated types and values.
soundness :: Group
soundness = Group "The lattice: sound, never claiming what is not so"
    [ ("a type called empty holds no value", withTests 2000 . property $ do
          ty    <- forAll genType
          value <- forAll genValue
          cover 5 "the value in the type" (inType ty value)
          case inType ty value of
              True  -> assert (not (R.holdsNothing known ty))
              False -> success)

    , ("a type found within another is", withTests 2000 . property $ do
          a     <- forAll genType
          b     <- forAll genType
          value <- forAll genValue
          cover 1 "found within" (R.within known a b)
          case R.within known a b && inType a value of
              True  -> assert (inType b value)
              False -> success)

    , ("bounds decide as the checker does", withTests 2000 . property $ do
          a     <- forAll genBounds
          b     <- forAll genBounds
          n     <- forAll (Gen.element [-1, 0, 0.5, 1, 2, 2.5, 3, 1 / 0, -1 / 0, 0 / 0])
          let value = L.Primitive (I.Number n)
          cover 2 "empty" (R.holdsNothing known a)
          cover 5 "within" (R.within known a b)
          case (R.holdsNothing known a, R.within known a b && inType a value) of
              (True, _) -> assert (not (inType a value))
              (_, True) -> assert (inType b value)
              _neither  -> success)

    , ("types certainly meeting are never disjoint", withTests 2000 . property $ do
          a <- forAll genType
          b <- forAll genType
          cover 2 "certainly meeting" (R.certainlyMeet known a b)
          case R.certainlyMeet known a b of
              True  -> assert (not (R.holdsNothing known (R.Inter a b)))
              False -> success)

    , ("a simplified type holds the same values", withTests 2000 . property $ do
          ty    <- forAll genType
          value <- forAll genValue
          cover 5 "simplified to another type" (R.simplify known ty /= ty)
          inType (R.simplify known ty) value === inType ty value)
    ]
    where
    known = R.Known { R.singletonIn    = R.singletonInBuiltIn
                    , R.declaredDomain = \_ _ -> Nothing
                    , R.relationHolds  = \name given value ->
                          case Map.lookup name primitiveRegistry of
                              Just handler -> case runReader (handler (initialPos "lattice") (map R.singletonValue (value : given))) L.emptyEnv of
                                                  L.Primitive (I.Boolean held) -> Just held
                                                  _noAnswer                    -> Nothing
                              Nothing      -> Nothing }


-- The lattice's checks where types are written: a type that holds no value, a case branch never
-- taken, a refinement's body always or never true; and nothing said where it is not known
checks :: Group
checks = Group "The lattice: empty types, branches never taken, bodies that add nothing"
      -- Required of a value, a parameter's, a result's or an assertion's type, an empty type is
      -- an error: nothing can be given. Asked, or a refinement's domain, it is warned of.
    [ ("a type of kinds that share no value",        failsWith "EmptyTypeRequired {emptyWritten = \"Number \\8745 Text\", emptyRequiredAs = \"the type of the parameter x\"}"
                                                              "let f (x : Number ∩ Text) = x\nlet g : Document =\n  ok = 1\n")
    , ("as a result type",                           failsWith "emptyRequiredAs = \"the result type\""
                                                              "let f x : Number ∩ Text = x\nlet g : Document =\n  ok = 1\n")
    , ("and an assertion's",                         failsWith "emptyRequiredAs = \"an assertion's type\""
                                                              "let g : Document =\n  r = 1 :: Number ∩ Text\n")
    , ("asked, it is warned of",                     warnsWith "The type \"a\" ∩ \"b\" holds no value"
                                                              "let g : Document =\n  r = \"a\" ∈ \"a\" ∩ \"b\"\n")
    , ("and answers false",                          compilesToJSON "let g : Document =\n  r = 1 ∈ Number ∩ Text\n"
                                                                    "{\"r\": false}")
    , ("as a refinement's domain, warned of",        warnsWith "holds no value"
                                                              "refinement Never =\n  doc \"Never.\"\n  <x ∈ Number ∩ Text : true>\nlet g : Document =\n  ok = 1\n")
    , ("and a refinement's argument, refused",       failsWith "emptyRequiredAs = \"the type of the parameter n\""
                                                              "refinement Never (n : Number ∩ Text) =\n  doc \"Never.\"\n  Number\nlet g : Document =\n  ok = 1\n")
    , ("and a key no record can have",               failsWith "EmptyTypeRequired"
                                                              "let f (r : Record k -> (Number ∩ Boolean) ..) = r\nlet g : Document =\n  ok = 1\n")
    , ("and a refinement's domain met with a kind",  failsWith "EmptyTypeRequired"
                                                              (person <> "let f (x : Person ∩ Text) = x\nlet g : Document =\n  ok = 1\n"))
    , ("a value in a refinement is kept",            warnsWithout "holds no value"
                                                              "let g : Document =\n  r = \"https://a.org\" :: Uri ∩ \"https://a.org\"\n")
    , ("as is what is not known",                    compilesWithoutWarnings "let f (x : Uri ∩ Date) = 1\nlet g : Document =\n  ok = 1\n")
    , ("an array type is never empty",               warnsWithout "holds no value"
                                                              "let g : Document =\n  r = [ ] :: Array (Number ∩ Text)\n")

      -- Branches
    , ("a branch within an earlier one",             warnsWith "an earlier branch, asking Record, takes every value it would"
                                                              (person <> "let k (r : Record) : Text =\n  r\n    | Record = \"r\"\n    | Person = \"p\"\n    | otherwise = \"o\"\nlet g : Document =\n  r = k (x = 1)\n"))
    , ("a value written twice",                      warnsWith "an earlier branch, asking 3, takes every value it would"
                                                              "let g : Document =\n  r = 3\n        | 3 = \"a\"\n        | 3 = \"b\"\n        | otherwise = \"c\"\n")
    , ("a branch the subject's type never meets",    warnsWith "the subject is in Number, which shares no value with Text"
                                                              "let k (n : Number) : Text =\n  n\n    | Text = \"t\"\n    | otherwise = \"n\"\nlet g : Document =\n  r = k 1\n")
    , ("a call's declared result is the subject's",  warnsWith "the subject is in \"painting\" ∪ \"print\", which shares no value with \"drawing\""
                                                              "let kind_of (w : Record) : \"painting\" ∪ \"print\" = \"print\"\nlet g : Document =\n  r = kind_of (x = 1)\n        | \"painting\" = \"p\"\n        | \"drawing\" = \"d\"\n        | otherwise = \"o\"\n")
    , ("as is a built-in's",                         warnsWith "the subject is in Text, which shares no value with Number"
                                                              "let g : Document =\n  r = to_string 1\n        | Number = \"n\"\n        | otherwise = \"o\"\n")
    , ("and an assertion's",                         warnsWith "the subject is in Number, which shares no value with Text"
                                                              "let k x =\n  x :: Number\n    | Text = \"t\"\n    | otherwise = \"o\"\nlet g : Document =\n  r = k 1\n")
    , ("an untyped call says nothing",               warnsWithout "the subject is in"
                                                              "let k x = x\nlet g : Document =\n  r = k 1\n        | Text = \"t\"\n        | otherwise = \"o\"\n")
    , ("a parameter bound again is not read",        warnsWithout "the subject is in"
                                                              "let k (n : Number) : Text =\n  n\n    | Text = \"t\"\n    | otherwise = \"n\"\n  where n = \"a\"\nlet g : Document =\n  r = k 1\n")
    , ("branches that may each be taken are not",    compilesWithoutWarnings
                                                              (person <> "let k (r : Record) : Text =\n  r\n    | Person = \"p\"\n    | Record = \"r\"\n    | otherwise = \"o\"\nlet g : Document =\n  r = k (x = 1)\n"))

      -- Bodies
    , ("a body its domain lies within adds nothing", warnsWith "The body of the refinement 'Always' adds nothing to its signature"
                                                              (person <> "refinement Always =\n  doc \"Always.\"\n  <r ∈ Person : r ∈ Has _label>\nlet g : Document =\n  ok = 1\n"))
    , ("a body meeting its domain in nothing",       warnsWith "The type Number ∩ Text holds no value"
                                                              "refinement Nothing =\n  doc \"Never.\"\n  <x ∈ Number : x ∈ Text>\nlet g : Document =\n  ok = 1\n")

      -- Bounds: comparisons with a number written are intervals
    , ("bounds that leave no number",                failsWith "emptyWritten = \"Gt 5 \\8745 Lt 3\""
                                                              "let f (x : Gt 5 ∩ Lt 3) = x\nlet g : Document =\n  ok = 1\n")
    , ("as does a value outside its bound",          failsWith "EmptyTypeRequired"
                                                              "let f (x : 2 ∩ Gt 3) = x\nlet g : Document =\n  ok = 1\n")
    , ("bounds that leave one are kept",             warnsWithout "holds no value"
                                                              "let f (x : Geq 3 ∩ Leq 3) = x\nlet g : Document =\n  ok = 1\n")
    , ("a branch within an earlier bound",           warnsWith "an earlier branch, asking Gt 1, takes every value it would"
                                                              "let k (n : Number) : Text =\n  n\n    | Gt 1 = \"a\"\n    | Gt 3 = \"b\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k 2\n")
    , ("a comparison heading a branch, too",         warnsWith "an earlier branch, asking Gt 3, takes every value it would"
                                                              "let k (n : Number) : Text =\n  n\n    | Gt 3 = \"a\"\n    | 5 = \"b\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k 2\n")
    , ("and against the subject's type",             warnsWith "the subject is in Text, which shares no value with Gt 3"
                                                              "let k (s : Text) : Text =\n  s\n    | Gt 3 = \"a\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k \"x\"\n")
    , ("a body that is a comparison is a type",      warnsWith "Gt 1600"
                                                              "refinement Late =\n  doc \"Late.\"\n  <x ∈ Number : x > 1600>\nlet g : Document =\n  ok = 1\n")
    , ("written infix too",                          warnsWith "Gt 1600 ∩ Lt 1900"
                                                              "refinement Period =\n  doc \"A period.\"\n  <x ∈ Number : x > 1600 and x < 1900>\nlet g : Document =\n  ok = 1\n")
    , ("covered by several earlier branches",        warnsWith "the earlier branches, asking \"painting\", \"print\", take every value it would between them"
                                                              "let k x =\n  x\n    | \"painting\" = \"a\"\n    | \"print\" = \"b\"\n    | \"painting\" ∪ \"print\" = \"c\"\n    | otherwise = \"d\"\nlet g : Document =\n  r = k \"x\"\n")
    , ("NaN alone still reaches a branch",           warnsWithout "never taken"
                                                              "let k (n : Number) : Text =\n  n\n    | Gt 3 = \"a\"\n    | Leq 3 = \"b\"\n    | Number = \"c\"\n    | otherwise = \"d\"\nlet g : Document =\n  r = k 1\n")
    , ("heads that cross are warned of",             warnsWith "This head crosses an earlier one, Gt 1"
                                                              "let k (n : Number) : Text =\n  n\n    | Gt 1 = \"a\"\n    | Lt 5 = \"b\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k 2\n")
    , ("with what they share",                       warnsWith "a value in Gt 1 ∩ Lt 5 takes the earlier branch"
                                                              "let k (n : Number) : Text =\n  n\n    | Gt 1 = \"a\"\n    | Lt 5 = \"b\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k 2\n")
    , ("heads nested narrower first are not",        warnsWithout "crosses"
                                                              "let k (n : Number) : Text =\n  n\n    | Gt 3 = \"a\"\n    | Gt 1 = \"b\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k 2\n")
    , ("nor heads the lattice cannot relate",        warnsWithout "crosses"
                                                              "refinement Titled =\n  doc \"t\"\n  Has _label\nrefinement Dated =\n  doc \"d\"\n  Has timespan\nlet k (r : Record) : Text =\n  r\n    | Titled = \"t\"\n    | Dated = \"d\"\n    | otherwise = \"o\"\nlet g : Document =\n  r = k (x = 1)\n")
    , ("a bound within a union of bounds",           warnsWith "an earlier branch, asking Gt 3 ∪ Leq 3, takes every value it would"
                                                              "let k (n : Number) : Text =\n  n\n    | Gt 3 ∪ Leq 3 = \"a\"\n    | Geq 0 = \"b\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k 1\n")
    , ("a type within a union of its kinds",         warnsWith "an earlier branch, asking Number ∪ Text, takes every value it would"
                                                              "let k x : Text =\n  x\n    | Number ∪ Text = \"a\"\n    | Gt 3 = \"b\"\n    | otherwise = \"c\"\nlet g : Document =\n  r = k 1\n")
    , ("a bound its domain lies within adds nothing", warnsWith "adds nothing to its signature"
                                                              "refinement Big =\n  doc \"Big.\"\n  <x ∈ Gt 10 : x > 5>\nlet g : Document =\n  ok = 1\n")

      -- Messages write types as simply as the built-ins allow
    , ("a key asked alone is written has",           warnsWith "Has _label"
                                                              "refinement Labelled =\n  doc \"Labelled.\"\n  <r ∈ Record : r ∈ Has _label>\nlet g : Document =\n  ok = 1\n")
    ]
    where
    person = "refinement Person =\n  doc \"A person.\"\n  Record type -> \"Person\"; _label -> Text ..\n"


-- A refinement applied to its arguments names its subject's type with each put in place, by name,
-- wherever it is written as a type; nothing else is touched
substitution :: Group
substitution = Group "The lattice: a refinement applied, its arguments put in place"
    [ ("with nothing given, a type is unchanged", property $ do
          ty <- forAll genType
          R.substitute Map.empty ty === ty)

    , ("every argument is put in place", property $ do
          ty     <- forAll genTemplate
          filler <- forAll genType
          assert (not (naming "p" (R.substitute (Map.singleton "p" filler) ty))))

    , ("a vector names an array of its length", withTests 1 . property $
          R.instantiate ["p", "n"] vector [R.Named R.RNumber, R.Is (R.IsNumber 3)]
          === Just (R.Inter (R.ArrayOf (R.Named R.RNumber)) (R.Applied "size" [R.Is (R.IsNumber 3)])))

    , ("given more or fewer, none", withTests 1 . property $
          R.instantiate ["p", "n"] vector [R.Named R.RNumber] === Nothing)

    , ("a name no argument has is kept", withTests 1 . property $
          R.instantiate ["p"] (R.ArrayOf (R.Named (R.RDefined "colour"))) [R.Named R.RText]
          === Just (R.ArrayOf (R.Named (R.RDefined "colour"))))

    , ("a binder keeps its name", withTests 1 . property $
          R.instantiate ["p"] (R.At (R.PositionAt 0) (R.Bind "p" (R.Named (R.RDefined "p")))) [R.Named R.RText]
          === Just (R.At (R.PositionAt 0) (R.Bind "p" (R.Named R.RText))))

    , ("arguments passed through are put in place in turn", withTests 1 . property $
          -- (define/refinement same <xs ⊢ (vector q m)> …), applied as (same text 2)
          let same = R.instantiate ["q", "m"] (R.Applied "vector" [R.Named (R.RDefined "q"), R.Named (R.RDefined "m")])
                                   [R.Named R.RText, R.Is (R.IsNumber 2)]
          in  (same >>= \case
                   R.Applied "vector" args -> R.instantiate ["p", "n"] vector args
                   _notVector              -> Nothing)
              === Just (R.Inter (R.ArrayOf (R.Named R.RText)) (R.Applied "size" [R.Is (R.IsNumber 2)])))
    ]
    where
    -- (define/refinement vector <xs ⊢ (∩ (array p) (size n))> (<p ⊢ refinement> <n ⊢ number>))
    vector = R.Inter (R.ArrayOf (R.Named (R.RDefined "p"))) (R.Applied "size" [R.Named (R.RDefined "n")])

    -- Whether a type still names the argument anywhere
    naming name = \case
        R.Named (R.RDefined n) -> n == name
        R.Union a b            -> naming name a || naming name b
        R.Inter a b            -> naming name a || naming name b
        R.Minus a b            -> naming name a || naming name b
        R.ArrayOf t            -> naming name t
        R.RecordOf _ ps        -> any (naming name . snd) ps
        R.At _ t               -> naming name t
        R.Bind _ t             -> naming name t
        R.Applied _ ts         -> any (naming name) ts
        R.Is _                 -> False
        R.Named _              -> False


-- Types as genType makes them, with the argument p written among their leaves
genTemplate :: Gen R.Type
genTemplate = Gen.recursive Gen.choice
    [ pure (R.Named (R.RDefined "p"))
    , genType ]
    [ R.Union <$> genTemplate <*> genTemplate
    , R.Inter <$> genTemplate <*> genTemplate
    , R.Minus <$> genTemplate <*> genTemplate
    , R.ArrayOf <$> genTemplate
    , R.Applied "size" . pure <$> genTemplate
    , R.RecordOf <$> Gen.element [R.Open, R.Closed] <*> Gen.list (Range.linear 1 2) ((,) <$> Gen.element keys <*> genTemplate)
    , R.At . R.KeyAt <$> Gen.element keys <*> genTemplate
    , R.Bind "x" <$> genTemplate ]


-- Types over the built-ins, singletons, record and array types, and ∪ ∩ ∖, with values written
-- where the built-ins' rules turn: a URI, a date, a duration, the empty text
genType :: Gen R.Type
genType = Gen.recursive Gen.choice
    [ R.Named <$> Gen.element [ R.RText, R.RLine, R.RUri, R.RDate, R.RDuration, R.RNumber, R.RBoolean
                              , R.RRecord, R.RArray, R.RData, R.RValue ]
    , R.Is <$> Gen.element singletons
    , R.Applied <$> Gen.element ["gt", "geq", "lt", "leq"] <*> (pure . R.Is . R.IsNumber <$> Gen.element [0, 1, 2.5])
    , R.Applied <$> Gen.element ["eq", "neq"] <*> (pure . R.Is <$> Gen.element singletons)
    , R.Applied "date/after" . pure . R.Is . R.IsText <$> Gen.element ["2019-01-01T00:00:00Z", "2021-01-01T00:00:00Z"]
    , R.Applied "text/contains" . pure . R.Is . R.IsText <$> Gen.element ["a", ""]
    ]
    [ R.Union <$> genType <*> genType
    , R.Applied "size" . pure <$> genType
    , R.Inter <$> genType <*> genType
    , R.Minus <$> genType <*> genType
    , R.ArrayOf <$> genType
    , R.RecordOf <$> Gen.element [R.Open, R.Closed] <*> Gen.list (Range.linear 1 2) ((,) <$> Gen.element keys <*> genType)
    , R.At . R.KeyAt <$> Gen.element keys <*> genType
    , R.At . R.PositionAt <$> Gen.int (Range.linear 0 2) <*> genType
    ]


-- Numbers bounded: number, a number written, comparisons with one, their meets and unions
genBounds :: Gen R.Type
genBounds = Gen.recursive Gen.choice
    [ pure (R.Named R.RNumber)
    , R.Is . R.IsNumber <$> Gen.element [0, 1, 2]
    , R.Applied <$> Gen.element ["gt", "geq", "lt", "leq"] <*> (pure . R.Is . R.IsNumber <$> Gen.element [0, 1, 2])
    ]
    [ R.Inter <$> genBounds <*> genBounds
    , R.Union <$> genBounds <*> genBounds ]


genValue :: Gen L.Expr
genValue = Gen.frequency
    [ (3, genData 2)
    , (2, singletonValue <$> Gen.element singletons)
    , (1, L.Record <$> traverse (\k -> (,) k . singletonValue <$> Gen.element singletons) ["a", "label"])
    , (1, L.Array . map singletonValue <$> Gen.list (Range.linear 0 3) (Gen.element singletons))
    ]


singletons :: [R.Singleton]
singletons =
    [ R.IsText "a", R.IsText "", R.IsText "https://a.org", R.IsText "P1D", R.IsText "2020-01-01T00:00:00Z"
    , R.IsNumber 0, R.IsNumber 1, R.IsNumber 2.5, R.IsBoolean True ]


keys :: [Text]
keys = ["a", "b", "label"]


singletonValue :: R.Singleton -> L.Expr
singletonValue = \case
    R.IsText    s -> L.Primitive (I.String s)
    R.IsNumber  n -> L.Primitive (I.Number n)
    R.IsBoolean b -> L.Primitive (I.Boolean b)
