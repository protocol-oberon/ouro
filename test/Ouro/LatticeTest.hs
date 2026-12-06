{-# LANGUAGE GADTs #-}

module Ouro.LatticeTest
( soundness
, checks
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

    , ("a simplified type holds the same values", withTests 2000 . property $ do
          ty    <- forAll genType
          value <- forAll genValue
          cover 5 "simplified to another type" (R.simplify known ty /= ty)
          inType (R.simplify known ty) value === inType ty value)
    ]
    where
    known = R.Known { R.singletonIn    = R.singletonInBuiltIn
                    , R.declaredDomain = const Nothing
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
    , ("a parameter bound again is not read",        warnsWithout "the subject is in"
                                                              "(define/procedure k ⊢ text (<n ⊢ number>) (let ($n \"a\") (case n ((∈ text) \"t\") (otherwise \"n\")))) (document g (:r (k 1)))")
    , ("branches that may each be taken are not",    compilesWithoutWarnings
                                                              (person <> "(define/procedure k ⊢ text (<r ⊢ record>) (case r ((∈ person) \"p\") ((∈ record) \"r\") (otherwise \"o\"))) (document g (:r (k (:x 1))))"))

      -- Bodies
    , ("a body its domain lies within adds nothing", warnsWith "The body of the refinement 'always' adds nothing to its signature"
                                                              (person <> "(define/refinement always (<r ⊢ person>) (doc \"Always.\") (has r _label)) (document g (:ok 1))"))
    , ("a body meeting its domain in nothing",       warnsWith "The type (∩ number text) holds no value"
                                                              "(define/refinement nothing (<x ⊢ number>) (doc \"Never.\") <x ∈ text>) (document g (:ok 1))")

      -- Messages write types as simply as the built-ins allow
    , ("a key asked alone is written has",           warnsWith "<r ⊢ (has _label)>"
                                                              "(define/refinement labelled (<r ⊢ record>) (doc \"Labelled.\") (has r _label)) (document g (:ok 1))")
    ]
    where
    person = "(define/refinement person <p ⊢ (record <type ↦ \"Person\"> <_label ↦ text>)> (doc \"A person.\")) "


-- Types over the built-ins, singletons, record and array types, and ∪ ∩ ∖, with values written
-- where the built-ins' rules turn: a URI, a date, a duration, the empty text
genType :: Gen R.Type
genType = Gen.recursive Gen.choice
    [ R.Named <$> Gen.element [ R.RText, R.RLine, R.RUri, R.RDate, R.RDuration, R.RNumber, R.RBoolean
                              , R.RRecord, R.RArray, R.RData, R.RValue ]
    , R.Is <$> Gen.element singletons
    ]
    [ R.Union <$> genType <*> genType
    , R.Inter <$> genType <*> genType
    , R.Minus <$> genType <*> genType
    , R.ArrayOf <$> genType
    , R.RecordOf <$> Gen.list (Range.linear 1 2) ((,) <$> Gen.element keys <*> genType)
    , R.At . R.KeyAt <$> Gen.element keys <*> genType
    , R.At . R.PositionAt <$> Gen.int (Range.linear 0 2) <*> genType
    ]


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
