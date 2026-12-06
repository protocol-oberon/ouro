{-# LANGUAGE GADTs #-}

module Ouro.LatticeTest
( soundness
, checks
, substitution
) where

import           Control.Monad.Reader         (runReader)
import qualified Data.Map.Strict              as Map
import qualified Data.Ouro.Internal.Expr      as I
import           Data.Ouro.Lisp.Eval.Builtins (primitiveRegistry)
import           Text.Megaparsec              (initialPos)
import qualified Data.Ouro.Lisp.Eval.Types    as L
import qualified Data.Ouro.Refinement         as R
import           Data.Text                    (Text)
import           Hedgehog
import qualified Hedgehog.Gen                 as Gen
import qualified Hedgehog.Range               as Range
import           Ouro.Generators              (genData, inType)
import           Utils                        (compilesWithoutWarnings, warnsWith, warnsWithout)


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
    [ ("a type of kinds that share no value",        warnsWith "The type (∩ number text) holds no value"
                                                              "(define/procedure f (<x ⊢ (∩ number text)>) x) (document g (:ok 1))")
    , ("as is one of two values",                    warnsWith "The type (∩ \"a\" \"b\") holds no value"
                                                              "(document g (:r <\"a\" ∈ (∩ \"a\" \"b\")>))")
    , ("and a key no record can have",               warnsWith "holds no value"
                                                              "(define/procedure f (<r ⊢ (record <k ↦ (∩ number boolean)>)>) r) (document g (:ok 1))")
    , ("and a refinement's domain met with a kind",  warnsWith "holds no value"
                                                              (person <> "(define/procedure f (<x ⊢ (∩ person text)>) x) (document g (:ok 1))"))
    , ("a value in a refinement is kept",            warnsWithout "holds no value"
                                                              "(document g (:r <\"https://a.org\" ⊢ (∩ uri \"https://a.org\")>))")
    , ("as is what is not known",                    compilesWithoutWarnings "(define/procedure f (<x ⊢ (∩ uri date)>) 1) (document g (:ok 1))")
    , ("an array type is never empty",               warnsWithout "holds no value"
                                                              "(document g (:r <(make array) ⊢ (array (∩ number text))>))")

      -- Branches
    , ("a branch within an earlier one",             warnsWith "an earlier branch, asking record, takes every value it would"
                                                              (person <> "(define/procedure k ⊢ text (<r ⊢ record>) (case r ((∈ record) \"r\") ((∈ person) \"p\") (otherwise \"o\"))) (document g (:r (k (:x 1))))"))
    , ("a value written twice",                      warnsWith "an earlier branch, asking 3, takes every value it would"
                                                              "(document g (:r (case 3 (3 \"a\") (3 \"b\") (otherwise \"c\"))))")
    , ("a branch the subject's type never meets",    warnsWith "the subject is in number, which shares no value with text"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((∈ text) \"t\") (otherwise \"n\"))) (document g (:r (k 1)))")
    , ("a call's declared result is the subject's",  warnsWith "the subject is in (∪ \"painting\" \"print\"), which shares no value with \"drawing\""
                                                              "(define/procedure kind-of ⊢ (∪ \"painting\" \"print\") (<w ⊢ record>) \"print\") (document g (:r (case (kind-of (:x 1)) (\"painting\" \"p\") (\"drawing\" \"d\") (otherwise \"o\"))))")
    , ("as is a built-in's",                         warnsWith "the subject is in text, which shares no value with number"
                                                              "(document g (:r (case (to-string 1) (number \"n\") (otherwise \"o\"))))")
    , ("and an assertion's",                         warnsWith "the subject is in number, which shares no value with text"
                                                              "(define/procedure k (x) (case <x ⊢ number> (text \"t\") (otherwise \"o\"))) (document g (:r (k 1)))")
    , ("an untyped call says nothing",               warnsWithout "the subject is in"
                                                              "(define/procedure k (x) x) (document g (:r (case (k 1) (text \"t\") (otherwise \"o\"))))")
    , ("a parameter bound again is not read",        warnsWithout "the subject is in"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (let ($n \"a\") (case n ((∈ text) \"t\") (otherwise \"n\")))) (document g (:r (k 1)))")
    , ("branches that may each be taken are not",    compilesWithoutWarnings
                                                              (person <> "(define/procedure k ⊢ text (<r ⊢ record>) (case r (person \"p\") (record \"r\") (otherwise \"o\"))) (document g (:r (k (:x 1))))"))

      -- Bodies
    , ("a body its domain lies within adds nothing", warnsWith "The body of the refinement 'always' adds nothing to its signature"
                                                              (person <> "(define/refinement always (<r ⊢ person>) (doc \"Always.\") (has r _label)) (document g (:ok 1))"))
    , ("a body meeting its domain in nothing",       warnsWith "The type (∩ number text) holds no value"
                                                              "(define/refinement nothing (<x ⊢ number>) (doc \"Never.\") <x ∈ text>) (document g (:ok 1))")

      -- Bounds: comparisons with a number written are intervals
    , ("bounds that leave no number",                warnsWith "The type (∩ (gt 5) (lt 3)) holds no value"
                                                              "(define/procedure f (<x ⊢ (∩ (gt 5) (lt 3))>) x) (document g (:ok 1))")
    , ("as does a value outside its bound",          warnsWith "holds no value"
                                                              "(define/procedure f (<x ⊢ (∩ 2 (gt 3))>) x) (document g (:ok 1))")
    , ("bounds that leave one are kept",             warnsWithout "holds no value"
                                                              "(define/procedure f (<x ⊢ (∩ (geq 3) (leq 3))>) x) (document g (:ok 1))")
    , ("a branch within an earlier bound",           warnsWith "an earlier branch, asking (gt 1), takes every value it would"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((∈ (gt 1)) \"a\") ((∈ (gt 3)) \"b\") (otherwise \"c\"))) (document g (:r (k 2)))")
    , ("a comparison heading a branch, too",         warnsWith "an earlier branch, asking (gt 3), takes every value it would"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((gt 3) \"a\") (5 \"b\") (otherwise \"c\"))) (document g (:r (k 2)))")
    , ("and against the subject's type",             warnsWith "the subject is in text, which shares no value with (gt 3)"
                                                              "(define/procedure k ⊢ text (<s ⊢ text>) (case s ((gt 3) \"a\") (otherwise \"c\"))) (document g (:r (k \"x\")))")
    , ("a body that is a comparison is a type",      warnsWith "<x ⊢ (gt 1600)>"
                                                              "(define/refinement late (<x ⊢ number>) (doc \"Late.\") (gt x 1600)) (document g (:ok 1))")
    , ("written infix too",                          warnsWith "<x ⊢ (∩ (gt 1600) (lt 1900))>"
                                                              "(define/refinement period (<x ⊢ number>) (doc \"A period.\") (and <x gt 1600> <x lt 1900>)) (document g (:ok 1))")
    , ("covered by several earlier branches",        warnsWith "the earlier branches, asking \"painting\", \"print\", take every value it would between them"
                                                              "(define/procedure k (x) (case x (\"painting\" \"a\") (\"print\" \"b\") ((∪ \"painting\" \"print\") \"c\") (otherwise \"d\"))) (document g (:r (k \"x\")))")
    , ("NaN alone still reaches a branch",           warnsWithout "never taken"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((> 3) \"a\") ((≤ 3) \"b\") (number \"c\") (otherwise \"d\"))) (document g (:r (k 1)))")
    , ("heads that cross are warned of",             warnsWith "This head crosses an earlier one, (gt 1)"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((> 1) \"a\") ((< 5) \"b\") (otherwise \"c\"))) (document g (:r (k 2)))")
    , ("with what they share",                       warnsWith "a value in (∩ (gt 1) (lt 5)) takes the earlier branch"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((> 1) \"a\") ((< 5) \"b\") (otherwise \"c\"))) (document g (:r (k 2)))")
    , ("heads nested narrower first are not",        warnsWithout "crosses"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((> 3) \"a\") ((> 1) \"b\") (otherwise \"c\"))) (document g (:r (k 2)))")
    , ("nor heads the lattice cannot relate",        warnsWithout "crosses"
                                                              "(define/refinement titled <r ⊢ (has _label)> (doc \"t\")) (define/refinement dated <r ⊢ (has timespan)> (doc \"d\")) (define/procedure k ⊢ text (<r ⊢ record>) (case r (titled \"t\") (dated \"d\") (otherwise \"o\"))) (document g (:r (k (:x 1))))")
    , ("a bound within a union of bounds",           warnsWith "an earlier branch, asking (∪ (gt 3) (leq 3)), takes every value it would"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (case n ((∪ (> 3) (≤ 3)) \"a\") ((≥ 0) \"b\") (otherwise \"c\"))) (document g (:r (k 1)))")
    , ("a type within a union of its kinds",         warnsWith "an earlier branch, asking (∪ number text), takes every value it would"
                                                              "(define/procedure k ⊢ text (x) (case x ((∪ number text) \"a\") ((> 3) \"b\") (otherwise \"c\"))) (document g (:r (k 1)))")
    , ("a bound its domain lies within adds nothing", warnsWith "adds nothing to its signature"
                                                              "(define/refinement big (<x ⊢ (gt 10)>) (doc \"Big.\") (gt x 5)) (document g (:ok 1))")

      -- Messages write types as simply as the built-ins allow
    , ("a key asked alone is written has",           warnsWith "<r ⊢ (has _label)>"
                                                              "(define/refinement labelled (<r ⊢ record>) (doc \"Labelled.\") (has r _label)) (document g (:ok 1))")
    ]
    where
    person = "(define/refinement person <p ⊢ (record <type ↦ \"Person\"> <_label ↦ text>)> (doc \"A person.\")) "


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
        R.RecordOf ps          -> any (naming name . snd) ps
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
    , R.RecordOf <$> Gen.list (Range.linear 1 2) ((,) <$> Gen.element keys <*> genTemplate)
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
    , R.RecordOf <$> Gen.list (Range.linear 1 2) ((,) <$> Gen.element keys <*> genType)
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
    , (1, L.Record I.EmptyMeta <$> traverse (\k -> (,) k . singletonValue <$> Gen.element singletons) ["a", "label"])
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
