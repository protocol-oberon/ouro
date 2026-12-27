module Ouro.ScopingTest
( baseline
, valuePatterns
, lexicalRecords
, callSiteArguments
, lexicalFunctions
, valueGetAndErrors
, cleanup
) where

import           Control.Exception  (evaluate)
import           Data.Text          (Text)
import qualified Data.Text          as T
import qualified Data.Text.Lazy     as TL
import           Hedgehog
import qualified Hedgehog.Gen       as Gen
import qualified Hedgehog.Range     as Range
import           Language.Ouroboros (CompilationResult (..), defaultOptions, toJSON)
import           System.Timeout     (timeout)
import           Utils              (compileG, compiledLike, compilesLike, compilesToJSON, failsToCompile, failsWith,
                                     tshow)


-- Each step of the scoping redesign registers its group in Main.hs once it lands.
-- 'baseline' holds behaviour that already works and must keep working.

baseline :: Group
baseline = Group "Scoping: baseline (must keep passing)"
    [ ("a pair never names its sibling",          failsWith "is a key of a record around it" "let g : Document =\n  a = b\n  b = 1\n")
    , ("nor a pair of a record around it",        failsWith "is a key of a record around it" "let g : Document =\n  x     = 1\n  inner =\n    y = x\n")
    , ("function defines shadow without leaking", compilesLike (T.unlines
                                                                 [ "let sandbox =\n  fenv = env\n  where env = \"dev\"\n"
                                                                 , "let g : Document =\n  genv = env\n  include sandbox\n  where env = \"prod\"\n" ])
                                                               "let g : Document =\n  genv = \"prod\"\n  fenv = \"dev\"\n")
    , ("functions are first-class values",        compilesLike (T.unlines
                                                                 [ "let mk v =\n  v = v\n"
                                                                 , "let call make =\n  include make 1\n  d = 2\n"
                                                                 , "let g : Document =\n  r = call mk\n" ])
                                                               "let g : Document =\n  r =\n    v = 1\n    d = 2\n")
    , ("arguments from a local call-site scope",  compilesLike "let f a =\n  out = a\nlet g : Document =\n  rec =\n    loc = loc\n    res = f loc\n    where loc = \"local\"\n"
                                                               "let g : Document =\n  rec =\n    loc = \"local\"\n    res =\n      out = \"local\"\n")
    , ("functions calling functions",             compilesLike "let inner b = b\nlet outer a = inner a\nlet g : Document =\n  r = outer 7\n"
                                                               "let g : Document =\n  r = 7\n")
    , ("unused arguments are not forced early",   compilesLike "let k a b = a\nlet g : Document =\n  a = a\n  b = b\n  where a = k 1 b\n        b = a\n"
                                                               "let g : Document =\n  a = 1\n  b = 1\n")
    , ("case alternatives, as a union",           compilesLike "let g : Document =\n  n = n\n  r = n\n        | \"Manet\" ∪ \"Proust\" = \"person\"\n        | otherwise = \"other\"\n  where n = \"Proust\"\n"
                                                               "let g : Document =\n  n = \"Proust\"\n  r = \"person\"\n")
    , ("case guards",                             compilesLike "let g : Document =\n  n = n\n  r = n\n        | Gt 100 = \"big\"\n        | otherwise = \"small\"\n  where n = 150\n"
                                                               "let g : Document =\n  n = 150\n  r = \"big\"\n")
    , ("cyclic bindings are an error",            failsToCompile "let g : Document =\n  a = a\n  where a = b\n        b = a\n")
    , ("wrong arity is an error",                 failsToCompile "let id a = a\nlet g : Document =\n  r = id 1 2\n")
    , ("direct recursion is an error",            failsToCompile "let f n = f n\nlet g : Document =\n  r = f 1\n")
    , ("where values stay private to their value", failsToCompile "let g : Document =\n  rec = a = 1\n        where hidden = 5\n  r   = hidden\n")
    , ("local functions shadow top-level ones",   compilesLike (T.unlines
                                                                 [ "let helper = \"top\"\n"
                                                                 , "let caller =\n  r = helper\n  where helper = \"local\"\n"
                                                                 , "let g : Document =\n  res = caller\n" ])
                                                               "let g : Document =\n  res =\n    r = \"local\"\n")
    , ("an expression can be replaced by its value", prop_substitution)
    ]

lexicalRecords :: Group
lexicalRecords = Group "Scoping: records are data, bindings shared"
    [ ("bindings evaluate in their own scope",    compilesToJSON "let g : Document =\n  y     = x\n  inner =\n    x = w\n    z = w\n    where w = \"inner\"\n  where x = \"outer\"\n"
                                                               "{\"y\": \"outer\", \"inner\": {\"x\": \"inner\", \"z\": \"inner\"}}")
    , ("and written on the pair's line",          compilesToJSON "let g : Document =\n  y     = x\n  inner = (x = w; z = w) where w = \"inner\"\n  where x = \"outer\"\n"
                                                               "{\"y\": \"outer\", \"inner\": {\"x\": \"inner\", \"z\": \"inner\"}}")
      -- A name is bound once in a where and the wheres inside it, so a nested record's where may not
      -- bind a name of the where around it
    , ("a nested record's where may not rebind the where's around it", failsWith "is bound by the where around it too"
                                                               "let g : Document =\n  y     = x\n  inner =\n    x = x\n    z = x\n    where x = \"inner\"\n  where x = \"outer\"\n")
    , ("nor written on the pair's line",          failsWith "is bound by the where around it too"
                                                               "let g : Document =\n  y     = x\n  inner = (x = x; z = x) where x = \"inner\"\n  where x = \"outer\"\n")
      -- A nested record's where is its own, so the enclosing record sees none of it (gap 94)
    , ("a nested record's where is its own alone", failsWith "variableName = \"x\""
                                                               "let g : Document =\n  y     = x\n  inner =\n    z = x\n    where x = \"inner\"\n")
    , ("right of its column too",                 compilesToJSON "let g : Document =\n  inner =\n    z = x\n      where x = \"inner\"\n"
                                                               "{\"inner\": {\"z\": \"inner\"}}")
    , ("each binding is evaluated once",          prop_sharedChain)
    ]

callSiteArguments :: Group
callSiteArguments = Group "Scoping: arguments evaluate at the call site"
    [ ("callee defines do not capture arguments", compilesLike (T.unlines
                                                                 [ "let f a =\n  out = a\n  where x = \"inside\"\n"
                                                                 , "let g : Document =\n  x   = x\n  res = f x\n  where x = \"outside\"\n" ])
                                                               "let g : Document =\n  x   = \"outside\"\n  res =\n    out = \"outside\"\n")
    , ("callee parameters do not capture arguments", compilesLike "let f a b = b\nlet g : Document =\n  a = a\n  r = f 1 a\n  where a = \"caller\"\n"
                                                               "let g : Document =\n  a = \"caller\"\n  r = \"caller\"\n")
    , ("nesting a call is not recursion",         compilesLike "let id a = a\nlet g : Document =\n  r = id (id 1)\n"
                                                               "let g : Document =\n  r = 1\n")
    ]

lexicalFunctions :: Group
lexicalFunctions = Group "Scoping: functions resolve names where they are defined"
    [ ("a function uses the helper defined next to it", compilesLike (T.unlines
                                                                 [ "let helper = \"defined next to uses-helper\"\n"
                                                                 , "let uses_helper = helper\n"
                                                                 , "let caller =\n  r = uses_helper\n  where helper = \"caller's own helper\"\n"
                                                                 , "let g : Document =\n  res = caller\n" ])
                                                               "let g : Document =\n  res =\n    r = \"defined next to uses-helper\"\n")
    ]

valuePatterns :: Group
valuePatterns = Group "Scoping: value patterns, no quoting"
    [ ("array head and rest",                     compilesLike "let g : Document =\n  t = t\n  r = t\n        | [?head | ?..rest] = rest\n        | otherwise = t\n  where t = [ 1 | 2 | 3 ]\n"
                                                               "let g : Document =\n  t = [ 1 | 2 | 3 ]\n  r = [ 2 | 3 ]\n")
    , ("record patterns match by key",            compilesLike (person "Record type -> \"Person\"; _label -> ?l .. = l") (personWith "\"Manet\""))
    , ("record patterns are open",                compilesLike (person "Record type -> \"Person\" .. = \"person\"") (personWith "\"person\""))
    , ("symbols in patterns compare by value",    compilesLike "let g : Document =\n  pt = pt\n  p  = p\n  r  = p\n         | Record type -> pt .. = \"yes\"\n         | otherwise = \"no\"\n  where pt = \"Person\"\n        p  = (type = \"Person\")\n"
                                                               "let g : Document =\n  pt = \"Person\"\n  p  =\n    type = \"Person\"\n  r  = \"yes\"\n")
    , ("patterns work on function results",       compilesLike "let mk n = (a = n)\nlet g : Document =\n  r = mk 1\n        | Record a -> ?v .. = v\n        | otherwise = 0\n"
                                                               "let g : Document =\n  r = 1\n")
    ]

valueGetAndErrors :: Group
valueGetAndErrors = Group "Scoping: binders read values, no hidden errors"
    [ ("a binder reads a function's result",      compilesLike "let mk n =\n  a = n\nlet a_of (r : Record a -> ?v ..) = v\nlet g : Document =\n  rec = made\n  r   = a_of made\n  where made = mk 1\n"
                                                               "let g : Document =\n  rec =\n    a = 1\n  r   = 1\n")
    , ("and a case's result",                     compilesLike "let a_of (r : Record a -> ?v ..) = v\nlet g : Document =\n  f   = f\n  rec = made\n  r   = a_of made\n  where f    = 1\n        made = (f\n                  | 1 = (a = \"one\")\n                  | otherwise = (a = \"other\"))\n"
                                                               "let g : Document =\n  f   = 1\n  rec =\n    a = \"one\"\n  r   = \"one\"\n")
    , ("and through an inlay",                    compilesLike "let mk n =\n  a = n\nlet inner_a (r : Record inner -> (Record a -> ?v ..) ..) = v\nlet g : Document =\n  rec = made\n  r   = inner_a made\n  where made = (inner = (x = 0; include (mk 1)))\n"
                                                               "let g : Document =\n  rec =\n    inner =\n      x = 0\n      a = 1\n  r   = 1\n")
    , ("errors in unused let bindings are reported", failsToCompile "let g : Document =\n  a = 1\n  where unused = 1 / 0\n")
    , ("errors in unused arguments are reported", failsToCompile "let k a b = a\nlet g : Document =\n  a = k 1 (1 / 0)\n")
    ]

cleanup :: Group
cleanup = Group "Scoping: cleanup"
    [ ("comparing functions is a type error",     failsToCompile "let id a = a\nlet g : Document =\n  s = id == id\n")
    ]


-- Substitution: replacing an arithmetic expression with its value never changes the output.
-- Ouro numbers are Doubles, which represent integers exactly only up to 2^53, so the
-- generated expressions stay within that range.
prop_substitution :: Property
prop_substitution = property $ do
    (src, value) <- forAll $ Gen.filter (\(_, v) -> abs v <= 2 ^ (53 :: Int)) genArith
    compiledLike ("let g : Document =\n  a = " <> src <> "\n") ("let g : Document =\n  a = " <> written value <> "\n")

    where
    genArith :: Gen (Text, Integer)
    genArith = Gen.recursive Gen.choice
                   [ (\n -> (written n, n)) <$> Gen.integral (Range.linear (-10) 10) ]
                   [ Gen.subterm2 genArith genArith (binOp "+" (+))
                   , Gen.subterm2 genArith genArith (binOp "-" (-))
                   , Gen.subterm2 genArith genArith (binOp "*" (*))
                   ]

    binOp op f (s1, v1) (s2, v2) = ("(" <> s1 <> " " <> op <> " " <> s2 <> ")", f v1 v2)

    -- ML writes no negative number (gap 93), so one is a subtraction from 0
    written :: Integer -> Text
    written n = case n < 0 of
        True  -> "(0 - " <> tshow (negate n) <> ")"
        False -> tshow n

-- A chain where every binding uses the previous one twice: 2^40 evaluations unless shared
prop_sharedChain :: Property
prop_sharedChain = withTests 1 . property $ do
    let n      = 40 :: Int
        link i = "        a" <> tshow i <> " = a" <> tshow (i - 1) <> " + a" <> tshow (i - 1) <> "\n"
        src    = "let g : Document =\n  r = a" <> tshow n <> "\n  where a0 = 1\n" <> T.concat (map link [1 .. n])

    result <- evalIO . timeout 5000000 $
                  case compileG src of
                      CompilationSuccess _ ast -> Just <$> evaluate (TL.length (toJSON defaultOptions ast))
                      CompilationFailure _ _   -> pure Nothing

    case result of
        Nothing       -> annotate "Timed out: bindings are being re-evaluated on every reference" >> failure
        Just Nothing  -> annotate "The chain failed to compile" >> failure
        Just (Just _) -> success


-- Helpers
-- A Manet record bound to 'p', with 'r' a case of it on the given branch, then otherwise
person :: Text -> Text
person branch = "let g : Document =\n  p = p\n  r = p\n        | " <> branch <> "\n        | otherwise = \"none\"\n  where p = " <> manet <> "\n"

personWith :: Text -> Text
personWith rValue = "let g : Document =\n  p = " <> manet <> "\n  r = " <> rValue <> "\n"

manet :: Text
manet = "(id = \"https://linked.art/example/person/manet\"; type = \"Person\"; _label = \"Manet\")"

