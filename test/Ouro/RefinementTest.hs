module Ouro.RefinementTest
( requirements
, kinds
, bodyless
, relations
, heads
) where

import qualified Data.Map.Strict           as Map
import qualified Data.Ouro.Internal.Expr   as I
import           Data.Ouro.Lisp.Eval.Types (Expr (..))
import qualified Data.Ouro.Refinement      as R
import           Data.Text                 (Text)
import qualified Data.Text                 as T
import           Hedgehog
import           MLUtils                   (compilesToJSON, compilesWithoutWarnings, failsWith,
                                            failsWithout, importsFailTimes, warnsWith, warnsWithout)
import qualified Utils                     as Lisp


-- A case takes its subject's type apart: each head a type written raw, asked of the subject,
-- the first that holds taken
heads :: Group
heads = Group "Case: heads are types, asked of the subject"
    [ ("a built-in type heads a branch",             compilesToJSON "let g : Document =\n  a = 2\n        | Text = \"t\"\n        | Number = \"n\"\n        | otherwise = \"o\"\n  b = \"x\"\n        | Number = \"n\"\n        | otherwise = \"o\"\n"
                                                                    "{\"a\": \"n\", \"b\": \"o\"}")
    , ("as does a refinement",                       compilesToJSON (person <> "let g : Document =\n  a = (type = \"Person\")\n        | Person = \"p\"\n        | otherwise = \"o\"\n  b = 1\n        | Person = \"p\"\n        | otherwise = \"o\"\n")
                                                                    "{\"a\": \"p\", \"b\": \"o\"}")
    , ("a set expression",                           compilesToJSON "let g : Document =\n  r = \"print\"\n        | \"painting\" ∪ \"print\" = \"art\"\n        | otherwise = \"other\"\n"
                                                                    "{\"r\": \"art\"}")
    , ("a record type",                              compilesToJSON "let g : Document =\n  r = (type = \"Group\")\n        | Record type -> \"Group\" .. = \"g\"\n        | otherwise = \"o\"\n"
                                                                    "{\"r\": \"g\"}")
    , ("a maplet type, its binder bound",            compilesToJSON "let g : Document =\n  r = (_label = \"Manet\")\n        | Record _label -> ?l = l\n        | otherwise = \"none\"\n"
                                                                    "{\"r\": \"Manet\"}")
    , ("a binder names the narrowed subject",        compilesToJSON "let g : Document =\n  r = 5\n        | (?n : Number) = n * 2\n        | otherwise = 0\n"
                                                                    "{\"r\": 10}")
    , ("a boolean value heads a branch",             compilesToJSON "let g : Document =\n  a = true\n        | true = \"yes\"\n        | otherwise = \"no\"\n  b = 1 > 2\n        | true = \"yes\"\n        | otherwise = \"no\"\n"
                                                                    "{\"a\": \"yes\", \"b\": \"no\"}")
    , ("a value written is matched as before",       compilesToJSON "let g : Document =\n  r = 3\n        | 3 = \"three\"\n        | otherwise = \"o\"\n"
                                                                    "{\"r\": \"three\"}")
    , ("a value named as a head is its singleton",   compilesToJSON "let g : Document =\n  r = 3\n        | Limit = \"same\"\n        | otherwise = \"o\"\n      where limit = 3\n"
                                                                    "{\"r\": \"same\"}")
    , ("a name nothing binds is an unknown refinement", failsWith "Unknown refinement: Limit"
                                                                 "let g : Document =\n  r = 3\n        | Limit = \"same\"\n        | otherwise = \"o\"\n")

      -- Written another way, retired until 0.10.0.0
      -- The Lisp's old heads, going with it: ML writes a head as a type, a union for alternatives
    , ("(∈ T) heading a branch is warned of",        Lisp.warnsWith "'(∈ T) heading a branch' is now written 'T alone, a head being a type: (T …)'"
                                                              "(document g (:r (case 2 ((∈ number) \"n\") (otherwise \"o\"))))")
    , ("as is a branch of alternatives",             Lisp.warnsWith "'a branch of alternatives, ((a b) …)' is now written 'a union, ((∪ a b) …)'"
                                                              "(document g (:r (case \"a\" ((\"a\" \"b\") \"ab\") (otherwise \"o\"))))")
    , ("as is when, a relation of the subject its section", warnsWith "'(when c) heading a branch' is now written '((gt 3) …)'"
                                                                     "let g : Document =\n  r = x\n        | When (Gt X 3) = \"big\"\n        | otherwise = \"small\"\n  where x = 5\n")
    , ("with a value named in it",                   warnsWith "'(when c) heading a branch' is now written '((gt limit) …)'"
                                                              "let g : Document =\n  r = x\n        | When (Gt X Limit) = \"big\"\n        | otherwise = \"small\"\n  where x     = 5\n        limit = 3\n")
    , ("any other condition a case on it",           warnsWith "'(when c) heading a branch' is now written '(case c (true …) (otherwise …))'"
                                                              "let g : Document =\n  r = x\n        | When Flag = \"yes\"\n        | otherwise = \"no\"\n  where x    = 5\n        flag = true\n")
    , ("a raw head is not",                          compilesWithoutWarnings "let g : Document =\n  r = 2\n        | Number = \"n\"\n        | otherwise = \"o\"\n")

      -- As it runs, what the earlier heads answered decides later ones, the branch taken the same
    , ("a head within one that failed is not asked", compilesToJSON (person <> "let g : Document =\n  r = (x = 1)\n        | Person = \"p\"\n        | Person ∩ Has x = \"px\"\n        | Record = \"r\"\n        | otherwise = \"o\"\n")
                                                                    "{\"r\": \"r\"}")
    , ("a head the earlier ones leave open is",      compilesToJSON (person <> "let g : Document =\n  r = (type = \"Person\" x = 1)\n        | Has y = \"y\"\n        | Person ∩ Has x = \"px\"\n        | otherwise = \"o\"\n")
                                                                    "{\"r\": \"px\"}")

      -- Results: judged against the type the model states the case gives
    , ("a case states what it gives",                compilesToJSON "let g : Document =\n  r = (2\n         | Number = \"n\"\n         | otherwise = \"o\") :: Text\n"
                                                                    "{\"r\": \"n\"}")
      -- ML's case states no type of its own: the type around it is asserted of its result
    , ("a branch outside it fails as it returns",    failsWith "role = Assertion"
                                                              "let k x = x\nlet g : Document =\n  r = (2\n         | Number = k 5\n         | otherwise = \"o\") :: Text\n")
    , ("and is reported where written, if known",    warnsWith "This branch gives 5, outside Text"
                                                              "let k x =\n  (x\n     | Number = 5\n     | otherwise = \"o\") :: Text\nlet g : Document =\n  r = k \"a\"\n")
    , ("as against a function's result",             warnsWith "This branch gives 2, outside Text"
                                                              "let f x : Text =\n  x\n    | 1 = \"one\"\n    | otherwise = 2\nlet g : Document =\n  r = f 1\n")
    , ("a result of kinds stated nowhere",           warnsWith "This case gives a text or a number, stated nowhere"
                                                              "let f x =\n  x\n    | 1 = \"one\"\n    | otherwise = 2\nlet g : Document =\n  r = f 1\n")
    , ("stated as a union, it is not",               warnsWithout "stated nowhere"
                                                              "let f x =\n  (x\n     | 1 = \"one\"\n     | otherwise = 2) :: Text ∪ Number\nlet g : Document =\n  r = f 1\n")
    , ("nor are results of one kind",                warnsWithout "stated nowhere"
                                                              "let f x =\n  x\n    | 1 = \"one\"\n    | otherwise = \"2020-01-01T00:00:00Z\"\nlet g : Document =\n  r = f 1\n")

      -- Stated by the written type around it: an assertion, a constant's type, the case a branch
      -- result is of; never the slot it is passed into
    , ("as against an assertion around it",          warnsWith "This branch gives 2, outside Text"
                                                              "let f (x : Number) =\n  (x | 1 = \"one\" | otherwise = 2) :: Text\nlet g : Document =\n  r = f 1\n")
    , ("an assertion stating a union states it",     warnsWithout "stated nowhere"
                                                              "let f (x : Number) =\n  to_string ((x | 1 = \"one\" | otherwise = 2) :: Text ∪ Number)\nlet g : Document =\n  r = f 1\n")
    , ("as against a constant's type",               warnsWith "This branch gives 2, outside Text"
                                                              "let c : Text =\n  1\n    | 1 = \"one\"\n    | otherwise = 2\nlet g : Document =\n  r = c\n")
    , ("a case in a branch's result, as its case",   warnsWith "This branch gives 2, outside Text"
                                                              "let f (x : Number) (y : Number) : Text =\n  x\n    | 1 = (y | 1 = 2 | otherwise = \"b\")\n    | otherwise = \"c\"\nlet g : Document =\n  r = f 2 2\n")
    , ("a case given as an argument, not as the function's result", warnsWithout "outside Text"
                                                              "let f (x : Number) : Text =\n  to_string (x | 1 = 2 | otherwise = 3)\nlet g : Document =\n  r = f 1\n")
    ]
    where
    person = "refinement Person =\n  doc \"A person.\"\n  Record type -> \"Person\" ..\n"


-- A built-in that answers yes or no about its subject is a relation: a refinement of its first
-- parameter given the rest, its value of the refinement kind, called as before
relations :: Group
relations = Group "Refinements: the built-in relations"
    [ ("a comparison is a refinement",               compilesToJSON "let g : Document =\n  a = gt ∈ Refinement\n  b = gt ∈ Procedure\n  c = date/before ∈ Refinement\n"
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("a procedure is not",                         compilesToJSON "let g : Document =\n  a = (+) ∈ Refinement\n  b = (++) ∈ Procedure\n"
                                                                    "{\"a\": false, \"b\": true}")
    , ("each is called as before",                   compilesToJSON "let g : Document =\n  a = 3 > 1\n  b = \"a\" == \"b\"\n  c = date/after \"2020-01-01T00:00:00Z\" \"2019-01-01T00:00:00Z\"\n"
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("size relates an array and its length",       compilesToJSON "let g : Document =\n  a = size [ 1 | 2 ] 2\n  b = size [ ] 0\n  c = size [ 1 ] 2\n"
                                                                    "{\"a\": true, \"b\": true, \"c\": false}")
    , ("its subject is an array",                    failsWith "role = ArgumentOf (Primitive \"size\") 1"
                                                              "let g : Document =\n  r = size \"ab\" 2\n")
    , ("and it is the array module's",               compilesToJSON "import std/array\nlet g : Document =\n  r = array/size [ 1 ] 1\n"
                                                                    "{\"r\": true}")

      -- In a type, a relation given all but its subject, (gt 1600), is a set
    , ("a section is asserted",                      compilesToJSON "let g : Document =\n  r = 1700 :: Gt 1600\n"
                                                                    "{\"r\": 1700}")
    , ("and asked",                                  compilesToJSON "let g : Document =\n  a = 1700 ∈ Gt 1600\n  b = 1580 ∈ Gt 1600\n  c = \"x\" ∈ Gt 1600\n"
                                                                    "{\"a\": true, \"b\": false, \"c\": false}")
    , ("outside it, the relation's rule",            failsWith "rule = Just \"A number greater than the one given.\""
                                                              "let g : Document =\n  r = 1580 :: Gt 1600\n")
    , ("blaming the assertion",                      failsWith "role = Assertion"
                                                              "let g : Document =\n  r = 1580 :: Gt 1600\n")
    , ("outside its domain too",                     failsWith "rule = Just \"A number greater than the one given.\""
                                                              "let g : Document =\n  r = \"x\" :: Gt 1600\n")
    , ("as a parameter's type, the caller",          failsWith "role = ArgumentOf (Defined \"y\") 1"
                                                              "let y (n : Number ∩ Gt 1600) = n\nlet g : Document =\n  r = y 1500\n")
    , ("at a key, with a date",                      failsWith "Key \"begin_of_the_begin\""
                                                              "let s (r : Record begin_of_the_begin -> (date/After \"2020-01-01T00:00:00Z\") ..) : Text = \"ok\"\nlet g : Document =\n  r = s (begin_of_the_begin = \"2019-05-01T00:00:00Z\")\n")
    , ("each relation in a type",                    compilesToJSON "let g : Document =\n  a = \"b\" ∈ Eq \"b\"\n  b = \"b\" ∈ Neq \"b\"\n  c = 2 ∈ Leq 2\n  d = \"Amsterdam\" ∈ text/Contains \"dam\"\n  e = [ 1 | 2 ] ∈ array/Contains 2\n  f = \"2020-01-01T00:00:00Z\" ∈ date/Before \"2021-01-01T00:00:00Z\"\n"
                                                                    "{\"a\": true, \"b\": false, \"c\": true, \"d\": true, \"e\": true, \"f\": true}")
    , ("size takes a type of lengths",               compilesToJSON "let g : Document =\n  a = [ 1 | 2 ] ∈ Size 2\n  b = [ ] ∈ Size (Gt 0)\n  c = [ 1 ] ∈ Size (Gt 0)\n"
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("a case branch asks one",                     compilesToJSON "let g : Document =\n  r = 5\n        | Gt 3 = \"big\"\n        | otherwise = \"small\"\n"
                                                                    "{\"r\": \"big\"}")
    , ("as a comparison heading it does",            compilesToJSON "let g : Document =\n  a = 5\n        | Gt 3 = \"big\"\n        | otherwise = \"small\"\n  b = 1\n        | Gt 3 = \"big\"\n        | otherwise = \"small\"\n"
                                                                    "{\"a\": \"big\", \"b\": \"small\"}")
    , ("a subject outside its domain takes the next", compilesToJSON "let g : Document =\n  r = \"x\"\n        | Gt 3 = \"big\"\n        | otherwise = \"not a number\"\n"
                                                                    "{\"r\": \"not a number\"}")
    , ("and with a value named",                     compilesToJSON "let g : Document =\n  a = 5\n        | Gt Limit = \"big\"\n        | otherwise = \"small\"\n  b = \"x\"\n        | Gt Limit = \"big\"\n        | otherwise = \"not a number\"\n  where limit = 3\n"
                                                                    "{\"a\": \"big\", \"b\": \"not a number\"}")
    , ("a parameter's too",                          compilesToJSON "let f (n : Number) (x : Data) =\n  x\n    | Gt N = \"big\"\n    | otherwise = \"other\"\nlet g : Document =\n  a = f 3 5\n  b = f 3 \"x\"\n"
                                                                    "{\"a\": \"big\", \"b\": \"other\"}")
    , ("a value computed is still a call",           compilesToJSON "let g : Document =\n  r = 5\n        | Gt (limit + 1) = \"big\"\n        | otherwise = \"small\"\n      where limit = 3\n"
                                                                    "{\"r\": \"big\"}")
    , ("which a text subject is refused by",         failsWith "actualRefinement = \"Text\""
                                                               "let g : Document =\n  r = \"x\"\n        | Gt (limit + 1) = \"big\"\n        | otherwise = \"small\"\n      where limit = 3\n")
    , ("a fn named is no value",                     failsWith "is a value written"
                                                               "let g : Document =\n  a = 5\n        | Gt F = \"big\"\n        | otherwise = \"small\"\n  where f = fn x => x\n")
    , ("and only that, never a refinement too",      failsWithout "Unknown refinement"
                                                               "let g : Document =\n  a = 5\n        | Gt F = \"big\"\n        | otherwise = \"small\"\n  where f = fn x => x\n")
    , ("nor a procedure",                            failsWithout "not a refinement"
                                                               "let half (x : Number) =\n  doc \"d\"\n  x\nlet f (n : Gt Half) =\n  doc \"d\"\n  n\nlet g : Document =\n  a = 1\n")

      -- What is written, checked where it is
    , ("an unknown relation, with the nearest",      failsWith "Unknown refinement: Gtt"
                                                              "let g : Document =\n  r = 1 :: Gtt 3\n")
    , ("a refinement takes its subject alone",       failsWith "IncorrectArity"
                                                              "refinement Titled =\n  doc \"t\"\n  Record\nlet g : Document =\n  r = 1 :: Titled 3\n")
    , ("a procedure is no relation",                 failsWith "'Double' is a function, not a refinement"
                                                              "let double x = x * 2\nlet g : Document =\n  r = 1 :: Double 3\n")
    , ("a relation's argument is a value written",   failsWith "A relation's argument in a type is a value written"
                                                              "let g : Document =\n  r = 1 :: Gt Number\n")
    , ("with as many as it takes",                   failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = 1 :: Gt 1 2\n")
    , ("a boolean is a value there like any other",  compilesToJSON "let g : Document =\n  a = true ∈ Eq true\n  b = false ∈ Eq true\n"
                                                                    "{\"a\": true, \"b\": false}")
    , ("as the whole of a signature's type, warned", warnsWith "A boolean, Eq true, is the whole of a type"
                                                              "let f (x : Eq true) = x\nlet g : Document =\n  r = f true\n")
    , ("as is a boolean written",                    warnsWith "A boolean, true, is the whole of a type"
                                                              "let f (flag : true) = flag\nlet g : Document =\n  r = f true\n")
    , ("but not inside a record type",               warnsWithout "is the whole of a type"
                                                              "let f (r : Record done -> true ..) = r\nlet g : Document =\n  r = f (done = true)\n")
    , ("nor in a question",                          warnsWithout "is the whole of a type"
                                                              "let g : Document =\n  r = true ∈ true\n")
    , ("a value made is no relation",                Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<x ⊢ (make array)>) x) (document g (:r (f 1)))")
    ]


-- A refinement true by its signature has no body: it is its domain, written bare or in
-- parentheses, and unfolds to it where it is checked, so a value outside it is the
-- refinement's own failure, in the role it is required in, its doc the rule. A body that is
-- true, or a type asked of the subject, is warned of, pointing to the binder.
bodyless :: Group
bodyless = Group "Refinements: body-less, true by their signature"
    [ ("a refinement with no body is its domain",    compilesToJSON (person <> "let g : Document =\n  r = (type = \"Person\") :: Person\n")
                                                                    "{\"r\": {\"type\": \"Person\"}}")
    , ("its subject may be in parentheses",          compilesToJSON "refinement Person =\n  doc \"A person.\"\n  Record type -> \"Person\" ..\nlet g : Document =\n  r = (type = \"Person\") :: Person\n"
                                                                    "{\"r\": {\"type\": \"Person\"}}")
    , ("outside it, the assertion is blamed",        failsWith "role = Assertion"
                                                              (person <> "let g : Document =\n  r = (type = \"Group\") :: Person\n"))
    , ("with its doc as the rule",                   failsWith "rule = Just \"A person.\""
                                                              (person <> "let g : Document =\n  r = (type = \"Group\") :: Person\n"))
    , ("and the trail through its domain",           failsWith "Asks \"person\""
                                                              (person <> "let g : Document =\n  r = (type = \"Group\") :: Person\n"))
    , ("as an argument, the caller",                 failsWith "role = ArgumentOf (Defined \"named\") 1"
                                                              (person <> "let named (p : Person) = 1\nlet g : Document =\n  r = named (type = \"Group\")\n"))
    , ("asked, it answers by its domain",            compilesToJSON (person <> "let g : Document =\n  a = (type = \"Person\") ∈ Person\n  b = (type = \"Group\") ∈ Person\n  c = 1 ∈ Person\n")
                                                                    "{\"a\": true, \"b\": false, \"c\": false}")
    , ("a case branch asks it",                      compilesToJSON (person <> "let g : Document =\n  r = (type = \"Person\")\n        | Person = \"a person\"\n        | otherwise = \"other\"\n")
                                                                    "{\"r\": \"a person\"}")
    , ("asked, it is true in its domain",            compilesToJSON (person <> "let g : Document =\n  r = (type = \"Person\") ∈ Person\n")
                                                                    "{\"r\": true}")
    , ("it may recurse through its domain",          compilesToJSON (nameTree <> "let g : Document =\n  r = (type = \"Name\" part = [ (type = \"Name\" content = \"Manet\") ]) :: Name-Tree\n")
                                                                    "{\"r\": {\"type\": \"Name\", \"part\": [{\"type\": \"Name\", \"content\": \"Manet\"}]}}")
    , ("and fails on a part outside it",             failsWith "rule = Just \"A Name, whose parts are Names.\""
                                                              (nameTree <> "let g : Document =\n  r = (type = \"Name\" part = [ (type = \"Name\" contents = \"Manet\") ]) :: Name-Tree\n"))
    , ("an unknown refinement in its domain is named", failsWith "Titeld"
                                                              "refinement T =\n  doc \"t\"\n  Titeld\nlet g : Document =\n  ok = 1\n")
    , ("a procedure still needs a body",             Lisp.failsWith "has no result expression"
                                                              "(define/procedure f (x)) (document g (:ok 1))")
    , ("a body-less refinement is not warned of",    compilesWithoutWarnings (person <> "let g : Document =\n  r = (type = \"Person\") :: Person\n"))

      -- A body that adds nothing to the signature
    , ("a body of true is warned of",                warnsWith "The body of the refinement 'Short' adds nothing to its signature"
                                                              "refinement Short =\n  doc \"Short.\"\n  <x ∈ Text : true>\nlet g : Document =\n  ok = 1\n")
    , ("a body that is a type is too, as its binder", warnsWith "refinement Painting = Record classified_as -> Value type -> \"HumanMadeObject\""
                                                              "refinement Painting =\n  doc \"A painting.\"\n  <w ∈ Record : w ∈ Has classified_as and w ∈ Record type -> \"HumanMadeObject\" ..>\nlet g : Document =\n  ok = 1\n")
      -- In the Lisp until gaps 85 and 97: ML refuses not ( … ) in a set-builder, and reads == as Eq
    , ("has, eq, or and not read as their types",    Lisp.warnsWith "Record ∖ (Has a ∪ Record type -> \"Group\")"
                                                              "(define/refinement other (<x ⊢ record>) (doc \"Other.\") (not (or (has x a) (∈ x <type ↦ \"Group\">)))) (document g (:ok 1))")
    , ("a text compared is its singleton",           Lisp.warnsWith "\"print\" ∪ \"painting\""
                                                              "(define/refinement kind (<x ⊢ text>) (doc \"A kind.\") (or (eq x \"print\") (eq x \"painting\"))) (document g (:ok 1))")
    , ("a body computing anything else is not",      warnsWithout "The body of the refinement"
                                                              "import std/text\nrefinement Short =\n  doc \"Short.\"\n  <x ∈ Text : text/length x < 10>\nlet g : Document =\n  ok = 1\n")
    , ("nor one asking of another value",            warnsWithout "The body of the refinement"
                                                              "refinement Same =\n  doc \"Same.\"\n  <x ∈ Text : \"a\" == x>\nlet g : Document =\n  ok = 1\n")
    ]
    where
    person   = "refinement Person =\n  doc \"A person.\"\n  Record type -> \"Person\" ..\n"
    nameTree = "refinement Name-Tree =\n  doc \"A Name, whose parts are Names.\"\n  Record type -> \"Name\" content -> Text .. ∪ Record type -> \"Name\" part -> (Array Name-Tree) ..\n"


-- A value outside a requirement is a Refinement Failed, which keeps, as data, what was required,
-- the value given and its kind, the role it was required in, and the trail from the requirement
-- down to the part that failed. Who is blamed is read off the role. These tests read the failure
-- as it is shown, so a field renamed is a test that fails, on purpose.
requirements :: Group
requirements = Group "Refinements: a failure, its role and its trail"
    [ -- The role: an argument, a result, an assertion
      ("an argument's role names the call and the position", failsWith "role = ArgumentOf (Defined \"double\") 1"
                                                              "let double (n : Number) = n * 2\nlet g : Document =\n  r = double \"x\"\n")
    , ("as a fn's does, unnamed",                     failsWith "role = ArgumentOf Lambda 1"
                                                              "let g : Document =\n  r = f \"x\"\n      where f = fn (n : Number) => n\n")
    , ("a result's role names the function",          failsWith "role = ResultOf (Defined \"label\")"
                                                              "let label who : Number = who\nlet g : Document =\n  r = label \"a\"\n")
    , ("an assertion's role is itself",               failsWith "role = Assertion"
                                                              "let g : Document =\n  a = 1 :: Text\n")
    , ("the value given is kept with its kind",       failsWith "given = \"Text\", givenKind = Just RText"
                                                              "let double (n : Number) = n * 2\nlet g : Document =\n  r = double \"x\"\n")

      -- Blame follows from the role, Findler and Felleisen's negative and positive positions
    , ("an argument blames the caller",               blames (R.ArgumentOf (R.Defined "f") 1) R.Caller)
    , ("a result blames the function called",         blames (R.ResultOf (R.Defined "f")) (R.Called (R.Defined "f")))
    , ("an assertion blames itself",                  blames R.Assertion R.Itself)
    , ("as a question does",                          blames R.Asked R.Itself)

      -- The trail: each step the check took into the value, down to the part that failed
    , ("a value that fails as a whole has no trail",  failsWith "trail = []"
                                                              "let g : Document =\n  a = 1 :: Text\n")
    , ("an array's element, counted from 1",          failsWith "stepPart = Element 2, stepType = Named RNumber"
                                                              "let f (xs : Array Number) = xs\nlet g : Document =\n  r = f [ 1 | \"x\" ]\n")
    , ("a record's key",                              failsWith "stepPart = Key \"label\", stepType = Named RText"
                                                              "let f (r : Record label -> Text ..) = r\nlet g : Document =\n  r = f (label = 1)\n")
    , ("a key that is missing",                       failsWith "stepPart = Missing \"label\""
                                                              "let f (r : Record label -> Text ..) = r\nlet g : Document =\n  r = f (name = \"a\")\n")
    , ("the operand of ∩ it is outside",              failsWith "stepPart = Whole, stepType = Named RText"
                                                              "let g : Document =\n  a = 1 :: Text ∩ Number\n")
    , ("and a refinement's body it broke in",         failsWith "stepPart = Body \"broken\""
                                                              "refinement Broken =\n  doc \"b\"\n  <x ∈ Text : (x :: Number) == 1>\nlet g : Document =\n  r = \"s\" :: Broken\n")

      -- A refinement whose body only asks a type is checked against the type, the trail going on
      -- through it; the trail's end says what was found there
    , ("a refinement that asks a type, through it",   failsWith "stepPart = Asks \"labelled\""
                                                              (labelled <> "let g : Document =\n  a = (label = 1) :: Labelled\n"))
    , ("down to the part that failed",                failsWith "stepPart = Key \"label\", stepType = Named RText}], found = Just \"Number\""
                                                              (labelled <> "let g : Document =\n  a = (label = 1) :: Labelled\n"))
    , ("its doc still the rule",                      failsWith "rule = Just \"has a string label\""
                                                              (labelled <> "let g : Document =\n  a = (label = 1) :: Labelled\n"))
    , ("asked, it is still false",                    compilesToJSON (labelled <> "let g : Document =\n  a = (label = 1) ∈ Labelled\n  b = (label = \"x\") ∈ Labelled\n")
                                                                   "{\"a\": false, \"b\": true}")
    , ("and a broken refinement inside it, an error", failsWith "stepPart = Body \"broken\""
                                                              "refinement Broken =\n  doc \"b\"\n  <x ∈ Text : (x :: Number) == 1>\nrefinement Holds-Broken =\n  doc \"h\"\n  <r ∈ Record : r ∈ Record k -> Broken ..>\nlet g : Document =\n  a = (k = \"s\") ∈ Holds-Broken\n")
    , ("a failure deep in an array says what it found", failsWith "found = Just \"Text\""
                                                              "let f (xs : Array Number) = xs\nlet g : Document =\n  r = f [ 1 | \"x\" ]\n")
    , ("and none without a trail",                    failsWith "trail = [], found = Nothing"
                                                              "let g : Document =\n  a = 1 :: Text\n")

      -- A value that is an error is not outside a type: it passes through a check as itself, so
      -- one mistake is one error, where it was made
    , ("an error in an array is reported once",       importsFailTimes 1 []
                                                              "let total (xs : Array Number) : Number = fold xs 0 (+)\nlet g : Document =\n  xs = [ \"a\" :: Number ]\n  r  = total xs\n")
    , ("as is one in a record",                       importsFailTimes 1 []
                                                              "let k_of (r : Record k -> Number ..) : Number = get r k\nlet g : Document =\n  rr =\n    k = \"b\" :: Number\n  s  = k_of rr\n")
    , ("and one checked as a whole",                  importsFailTimes 1 []
                                                              "let f (n : Number) = n\nlet g : Document =\n  x = \"a\" :: Number\n  r = f x\n")

      -- A defined refinement: its rule is its doc, and its domain is asked first
    , ("a defined refinement's rule is its doc",      failsWith "rule = Just \"has a title\""
                                                              (titled <> "let g : Document =\n  r = (a = 1) :: Titled\n"))
    , ("a value outside its domain fails as its argument", failsWith "role = ArgumentOf (Defined \"titled\") 1"
                                                              (titled <> "let g : Document =\n  r = 1 :: Titled\n"))

      -- ∈ asks: outside, the answer is false; a refinement broken in its body is still an error
    , ("∈ is false outside a refinement",             compilesToJSON (titled <> "let g : Document =\n  r = (a = 1) ∈ Titled\n")
                                                                   "{\"r\": false}")
    , ("and outside its domain",                      compilesToJSON (titled <> "let g : Document =\n  r = 1 ∈ Titled\n")
                                                                   "{\"r\": false}")
    , ("but a broken body is an error, in a union too", failsWith "stepPart = Body \"broken\""
                                                              "refinement Broken =\n  doc \"b\"\n  <x ∈ Text : (x :: Number) == 1>\nlet g : Document =\n  r = \"s\" ∈ Broken ∪ Number\n")
    ]

    where
    titled = "refinement Titled =\n  doc \"has a title\"\n  <r ∈ Record : has r title>\n"

    labelled = "refinement Labelled =\n  doc \"has a string label\"\n  <r ∈ Record : r ∈ Record label -> Text ..>\n"

    blames role party = withTests 1 . property $ R.blame role === party


-- Every level of the built-in tree is a refinement that can be written: value, data and its
-- kinds, function, procedure and refinement. A function keeps its kind from its definition, a
-- built-in being a procedure. A value outside a built-in refinement is drawn in the tree, both
-- marked, unless the two are kinds of data side by side.
kinds :: Group
kinds = Group "Refinements: every level of the tree is written"
    [ ("each function is of its kind",                compilesToJSON (functions <> "let g : Document =\n  a1 = double ∈ Procedure\n  a2 = double ∈ Refinement\n  a3 = short ∈ Refinement\n  a4 = short ∈ Procedure\n  a5 = double ∈ Function\n  a6 = short ∈ Function\n")
                                                                   "{\"a1\": true, \"a2\": false, \"a3\": true, \"a4\": false, \"a5\": true, \"a6\": true}")
    , ("a built-in and a fn are procedures",          compilesToJSON "let g : Document =\n  a1 = (+) ∈ Procedure\n  a2 = (+) ∈ Refinement\n  a3 = (fn x => x) ∈ Procedure\n"
                                                                   "{\"a1\": true, \"a2\": false, \"a3\": true}")
    , ("data is what can be written, value everything", compilesToJSON (functions <> "let g : Document =\n  a1 = 1 ∈ Data\n  a2 = 1 ∈ Value\n  a3 = double ∈ Data\n  a4 = double ∈ Value\n  a5 = \"s\" ∈ Function\n")
                                                                   "{\"a1\": true, \"a2\": true, \"a3\": false, \"a4\": true, \"a5\": false}")
    , ("a function outside data fails",               failsWith "expectedRefinement = \"Data\""
                                                              (functions <> "let g : Document =\n  a = double :: Data\n"))

      -- The kinds are shapes; data is a region, checked through what a sequence holds
    , ("sequence holds the containers",               compilesToJSON "let g : Document =\n  a = [ 1 ] ∈ Sequence\n  b = (k = 1) ∈ Sequence\n  c = 1 ∈ Sequence\n"
                                                                     "{\"a\": true, \"b\": true, \"c\": false}")
    , ("data is checked through a sequence",          compilesToJSON "let g : Document =\n  a = [ 1 | (k = \"v\") ] ∈ Data\n  b = [ 1 | [ not ] ] ∈ Data\n"
                                                                     "{\"a\": true, \"b\": false}")
    , ("an array holding a function is an array",     compilesToJSON "let g : Document =\n  a = [ not ] ∈ Array\n  b = [ not ] ∈ Sequence\n"
                                                                     "{\"a\": true, \"b\": true}")
      -- The Lisp's old spelling, going with it
    , ("function, both kinds named as one, is warned of", Lisp.warnsWith "'function' is now written 'procedure, or refinement'"
                                                                    "(define/procedure f (<p ⊢ function>) (doc \"d\") 1) (document g (:a 1))")

      -- A refinement is a set, asked and never called; asks gives its question as a procedure
    , ("asks gives a refinement's question",          compilesToJSON (small <> "let g : Document =\n  a = forall [ 1 | 2 ] (asks small)\n  b = filter [ 1 | 5 | 2 ] (asks small)\n")
                                                                     "{\"a\": true, \"b\": [1, 2]}")
    , ("a refinement called is refused",              failsWith "'Small' is a refinement, a set of values, and never called."
                                                                (small <> "let g : Document =\n  a = small 1\n"))
    , ("asked instead",                               failsWith "Perhaps ask it: 1 \\8712 Small."
                                                                (small <> "let g : Document =\n  a = small 1\n"))
    , ("and one given to be called",                  failsWith "Perhaps give the question it asks of each value: fn x => x \\8712 Small."
                                                                (small <> "let g : Document =\n  a = forall [ 1 | 2 ] small\n"))
    , ("a refinement parameter called too",           failsWith "Perhaps ask it: x \\8712 P."
                                                                "let f (p : Refinement) (x : Number) =\n  doc \"d\"\n  p x\nlet g : Document =\n  a = 1\n")
    , ("asks still takes one",                        compilesToJSON (small <> "let g : Document =\n  a = forall [ 1 | 2 ] (asks small)\n")
                                                                     "{\"a\": true}")
      -- The number tower: natural ⊂ integer ⊂ number, the whole numbers, finite, and those from 0
    , ("integer and natural, the whole numbers",      compilesToJSON "let g : Document =\n  a = 3 ∈ Integer\n  b = 2.5 ∈ Integer\n  c = (0 - 1) ∈ Natural\n  d = 0 ∈ Natural\n  e = \"3\" ∈ Integer\n"
                                                                     "{\"a\": true, \"b\": false, \"c\": false, \"d\": true, \"e\": false}")
    , ("a fraction is no integer",                    failsWith "actualRefinement = \"a number with a fraction\""
                                                                "let g : Document =\n  a = 2.5 :: Integer\n")
    , ("a negative no natural",                       failsWith "actualRefinement = \"a negative integer\""
                                                                "let g : Document =\n  a = (0 - 1) :: Natural\n")
    , ("each within the one above",                   compilesToJSON "let f (n : Integer) : Number =\n  doc \"d\"\n  n\nlet g : Document =\n  a = f (4 :: Natural)\n"
                                                                     "{\"a\": 4}")

      -- A type variable, Lean's: a, α, a1, α₂, where nothing of its name is bound: value, as checked
    , ("a single letter is a type variable",          compilesToJSON "let f (x : A) : A =\n  doc \"d\"\n  x\nlet g : Document =\n  one = f 1\n  two = f \"s\"\n"
                                                                     "{\"one\": 1, \"two\": \"s\"}")
    , ("a Greek one too, in an array",                compilesToJSON "let f (xs : Array Α) : Array Α =\n  doc \"d\"\n  xs\nlet g : Document =\n  one = f [ 1 | \"s\" ]\n"
                                                                     "{\"one\": [1, \"s\"]}")
    , ("a letter and digits, as Lean's strict rule",  compilesToJSON "let f (x : A1) : A1 =\n  doc \"d\"\n  x\nlet g : Document =\n  one = f true\n"
                                                                     "{\"one\": true}")
    , ("or subscripts",                               compilesToJSON "let f (x : Α₂) : Α₂ =\n  doc \"d\"\n  x\nlet g : Document =\n  one = f true\n"
                                                                     "{\"one\": true}")
    , ("a word is never one",                         failsWith "is named 'Elem'"
                                                                    "let f (x : Elem) : Elem =\n  doc \"d\"\n  x\nlet g : Document =\n  one = f true\n")
      -- The Lisp's, going with it: ML reads no word between tildes at all
    , ("nor a word between tildes, retired",          Lisp.failsWith "is named '~element~'"
                                                                    "(define/procedure f ⊢ ~element~ (<x ⊢ ~element~>) (doc \"d\") x) (document g (:one (f true)))")
    , ("a single-letter value bound there is that value", failsWith "RefinementFailed"
                                                                    "let f (n : Number) (m : N) : Number =\n  doc \"d\"\n  m\nlet g : Document =\n  one = f 3 4\n")
    , ("a typo of a refinement stays one",            failsWith "Unknown refinement: Titeld"
                                                                "let f (x : Titeld) =\n  doc \"d\"\n  x\nlet g : Document =\n  one = 1\n")
    , ("a refinement named as a variable is warned of", warnsWith "The refinement 'P' takes a type variable's name"
                                                                  "refinement P =\n  doc \"d\"\n  Number\nlet g : Document =\n  one = 1 ∈ P\n")
    , ("a variable in no parameter is refused",       failsWith "names the type variable 'a', which no parameter's type names"
                                                                "let f (x : Number) : A =\n  doc \"d\"\n  x\nlet g : Document =\n  one = f 1\n")
    , ("one in no result is warned of",               warnsWith "The type variable 'a' of 'f' is in no result"
                                                                "let f (x : A) (y : A) : Number =\n  doc \"d\"\n  1\nlet g : Document =\n  one = f 1 2\n")
    , ("every one of a refinement's",                 warnsWith "The type variable 'a' of 'same' is in no result"
                                                                "refinement Same (y : A) =\n  doc \"d\"\n  A\nlet g : Document =\n  one = 1 ∈ Same 1\n")
    , ("one conserved is neither",                    compilesWithoutWarnings "let f (x : A) : A =\n  doc \"d\"\n  x\nlet g : Document =\n  one = f 1\n")
      -- A failure on a conserving call's result explained, its variable read off the type
      -- asserted, one-way, by what is written
    , ("a variable reads the type at its place",      withTests 1 . property $
                                                      readOff (var "a") (named "year") === Just [("a", named "year")])
    , ("an array's elements too",                     withTests 1 . property $
                                                      readOff (R.ArrayOf (var "a")) (R.ArrayOf (named "titled")) === Just [("a", named "titled")])
    , ("through an intersection, by its part",        withTests 1 . property $
                                                      readOff (R.Inter (R.ArrayOf (var "a")) (R.Applied "size" [R.Is (R.IsNumber 3)]))
                                                              (R.ArrayOf (named "titled")) === Just [("a", named "titled")])
    , ("two readings that differ read nothing",       withTests 1 . property $
                                                      readOff (R.Inter (var "a") (R.ArrayOf (var "a"))) (R.Inter (named "year") (R.ArrayOf (named "text")))
                                                          === Nothing)
    , ("nor does a type nowhere read",                withTests 1 . property $
                                                      readOff (R.ArrayOf (var "a")) (named "year") === Nothing)
    , ("an argument outside is the argument's fault", failsWith "conservation = Just \"min keeps what its arguments share, and an element of its argument 'xs' is not Year\""
                                                                (year <> "let g : Document =\n  a = min [ 2210 | 3000 ] :: Year\n"))
    , ("none outside, the body's",                    failsWith "conservation = Just \"first keeps what its arguments share; they are Year, so its result should be too\""
                                                                (year <> "let first (xs : Array A) : A =\n  doc \"d\"\n  3000\nlet g : Document =\n  a = first [ 1990 ] :: Year\n"))
    , ("through a let's binding",                     failsWith "conservation = Just \"min keeps"
                                                                (year <> "let g : Document =\n  a = m :: Year\n  where m = min [ 2210 ]\n"))
    , ("a call conserving nothing is plain",          failsWith "conservation = Nothing"
                                                                (year <> "let g : Document =\n  a = 2000 + 500 :: Year\n"))
    , ("and a question meets no conservation",        compilesToJSON (year <> "let g : Document =\n  a = min [ 2210 ] ∈ Year\n")
                                                                     "{\"a\": false}")
    , ("and is the refinement where a type names it", compilesToJSON "refinement P =\n  doc \"d\"\n  Gt 0\nlet g : Document =\n  one = 1 ∈ P\n  two = (0 - 1) ∈ P\n"
                                                                     "{\"one\": true, \"two\": false}")
    , ("never a branch's head, nor a type",           warnsWithout "a refinement called"
                                                                   (small <> "let g : Document =\n  a = 1\n        | Small = \"s\"\n        | otherwise = \"o\"\n  b = 1 ∈ Small\n"))

      -- The tree in a message
    , ("the tree opens only the branches to a mark",  withTests 1 . property $
                                                      fmap (length . filter (not . T.null) . drop 1 . T.lines) (tree R.RProcedure number) === Just 8)
    , ("folding a branch with no mark below it",      withTests 1 . property $
                                                      fmap (any (T.isInfixOf "Text …") . T.lines) (tree R.RProcedure number) === Just True)
    , ("a marked one too, when nothing below is",     withTests 1 . property $
                                                      fmap (any (T.isInfixOf "Sequence …") . T.lines) (tree R.RSequence number) === Just True)
    , ("data drawn below the tree, a region",         withTests 1 . property $
                                                      fmap (any (\l -> T.isInfixOf "Data" l && T.isInfixOf "◀ required" l) . T.lines) (tree R.RData number) === Just True)
    , ("every built-in refinement is in the tree",    withTests 1 . property $
                                                      length R.builtInRefinements === 16)
    , ("marking the refinement required",             withTests 1 . property $
                                                      markedRow "◀ required" R.RProcedure number === Just "Procedure")
    , ("and the kind given",                          withTests 1 . property $
                                                      markedRow "◀ given" R.RProcedure number === Just "Number")
    , ("when the two are far apart",                  withTests 1 . property $
                                                      markedRow "◀ given" R.RUri number === Just "Number")
    , ("but not when they are kinds of data side by side", withTests 1 . property $
                                                      tree R.RText number === Nothing)

      -- A refinement over value says nothing about its subject
    , ("a refinement over value is warned of",        warnsWith "The refinement 'Anything' is declared over value"
                                                              "refinement Anything =\n  doc \"a\"\n  <x ∈ Value : true>\nlet g : Document =\n  a = 1 ∈ Anything\n")
    , ("but not one over data",                       warnsWithout "declared over value"
                                                              "refinement Anything =\n  doc \"a\"\n  <x ∈ Data : true>\nlet g : Document =\n  a = 1 ∈ Anything\n")
    ]

    where
    functions = "let double x = x\nrefinement Short =\n  doc \"r\"\n  <x ∈ Text : true>\n"
    small     = "refinement Small =\n  doc \"Below 3.\"\n  <n ∈ Number : n ∈ Lt 3>\n"
    year      = "refinement Year =\n  doc \"A year.\"\n  Number ∩ Geq 1000 ∩ Leq 2100\n"

    var   = R.Named . R.RDefined
    named = R.Named . R.RDefined
    readOff declared asserted = Map.toList <$> R.variablesRead R.isTypeVariable (\_ _ -> Nothing) declared asserted

    number = Primitive (I.Number 1)

    tree = R.refinementTree

    -- The name on the row that carries the mark, the tree's branches trimmed from it
    markedRow :: Text -> R.Refinement -> Expr -> Maybe Text
    markedRow mark required value = do
        drawn <- tree required value
        row   <- case filter (mark `T.isSuffixOf`) (T.lines drawn) of
                     [only] -> Just only
                     _rows  -> Nothing
        case T.words (T.filter (`notElem` ("├└│─" :: String)) row) of
            name : _ -> Just name
            []       -> Nothing
