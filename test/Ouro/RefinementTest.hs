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
import           Utils                     (compilesToJSON, compilesWithoutWarnings, failsWith,
                                            failsWithout, importsFailTimes, warnsWith, warnsWithout)


-- A case takes its subject's type apart: each head a type written raw, asked of the subject,
-- the first that holds taken
heads :: Group
heads = Group "Case: heads are types, asked of the subject"
    [ ("a built-in type heads a branch",             compilesToJSON "(document g (:a (case 2 (text \"t\") (number \"n\") (otherwise \"o\")) :b (case \"x\" (number \"n\") (otherwise \"o\"))))"
                                                                    "{\"a\": \"n\", \"b\": \"o\"}")
    , ("as does a refinement",                       compilesToJSON (person <> "(document g (:a (case (make record :type \"Person\") (person \"p\") (otherwise \"o\")) :b (case 1 (person \"p\") (otherwise \"o\"))))")
                                                                    "{\"a\": \"p\", \"b\": \"o\"}")
    , ("a set expression",                           compilesToJSON "(document g (:r (case \"print\" ((∪ \"painting\" \"print\") \"art\") (otherwise \"other\"))))"
                                                                    "{\"r\": \"art\"}")
    , ("a record type",                              compilesToJSON "(document g (:r (case (make record :type \"Group\") ((record <type ↦ \"Group\">) \"g\") (otherwise \"o\"))))"
                                                                    "{\"r\": \"g\"}")
    , ("a maplet type, its binder bound",            compilesToJSON "(document g (:r (case (make record :_label \"Manet\") (<_label ↦ ?l> l) (otherwise \"none\"))))"
                                                                    "{\"r\": \"Manet\"}")
    , ("a binder names the narrowed subject",        compilesToJSON "(document g (:r (case 5 (<?n ⊢ number> (* n 2)) (otherwise 0))))"
                                                                    "{\"r\": 10}")
    , ("a boolean value heads a branch",             compilesToJSON "(document g (:a (case true (true \"yes\") (otherwise \"no\")) :b (case (gt 1 2) (true \"yes\") (otherwise \"no\"))))"
                                                                    "{\"a\": \"yes\", \"b\": \"no\"}")
    , ("a value written is matched as before",       compilesToJSON "(document g (:r (case 3 (3 \"three\") (otherwise \"o\"))))"
                                                                    "{\"r\": \"three\"}")
    , ("a value named as a head is its singleton",   compilesToJSON "(document g (:r (let ($limit 3) (case 3 (limit \"same\") (otherwise \"o\")))))"
                                                                    "{\"r\": \"same\"}")
    , ("a name nothing binds is an unknown refinement", failsWith "Unknown refinement: Limit"
                                                                 "(document g (:r (case 3 (limit \"same\") (otherwise \"o\"))))")

      -- Written another way, retired until 0.10.0.0
    , ("(∈ T) heading a branch is warned of",        warnsWith "'(∈ T) heading a branch' is now written 'T alone, a head being a type: (T …)'"
                                                              "(document g (:r (case 2 ((∈ number) \"n\") (otherwise \"o\"))))")
    , ("as is a branch of alternatives",             warnsWith "'a branch of alternatives, ((a b) …)' is now written 'a union, ((∪ a b) …)'"
                                                              "(document g (:r (case \"a\" ((\"a\" \"b\") \"ab\") (otherwise \"o\"))))")
    , ("as is when, a relation of the subject its section", warnsWith "'(when c) heading a branch' is now written '((gt 3) …)'"
                                                                     "(document g (let ($x 5) (:r (case x ((when (gt x 3)) \"big\") (otherwise \"small\")))))")
    , ("with a value named in it",                   warnsWith "'(when c) heading a branch' is now written '((gt limit) …)'"
                                                              "(document g (let ($x 5 $limit 3) (:r (case x ((when (gt x limit)) \"big\") (otherwise \"small\")))))")
    , ("any other condition a case on it",           warnsWith "'(when c) heading a branch' is now written '(case c (true …) (otherwise …))'"
                                                              "(document g (let ($x 5 $flag true) (:r (case x ((when flag) \"yes\") (otherwise \"no\")))))")
    , ("a raw head is not",                          compilesWithoutWarnings "(document g (:r (case 2 (number \"n\") (otherwise \"o\"))))")

      -- As it runs, what the earlier heads answered decides later ones, the branch taken the same
    , ("a head within one that failed is not asked", compilesToJSON (person <> "(document g (:r (case (make record :x 1) (person \"p\") ((∩ person (has x)) \"px\") (record \"r\") (otherwise \"o\"))))")
                                                                    "{\"r\": \"r\"}")
    , ("a head the earlier ones leave open is",      compilesToJSON (person <> "(document g (:r (case (make record :type \"Person\" :x 1) ((has y) \"y\") ((∩ person (has x)) \"px\") (otherwise \"o\"))))")
                                                                    "{\"r\": \"px\"}")

      -- Results: judged against the type the model states the case gives
    , ("a case states what it gives",                compilesToJSON "(document g (:r (case ⊢ text 2 (number \"n\") (otherwise \"o\"))))"
                                                                    "{\"r\": \"n\"}")
    , ("a branch outside it fails as it returns",    failsWith "role = CaseResult"
                                                              "(define/procedure k (x) x) (document g (:r (case ⊢ text 2 (number (k 5)) (otherwise \"o\"))))")
    , ("and is reported where written, if known",    warnsWith "This branch gives 5, outside Text"
                                                              "(define/procedure k (x) (case ⊢ text x (number 5) (otherwise \"o\"))) (document g (:r (k \"a\")))")
    , ("as against a function's result",             warnsWith "This branch gives 2, outside Text"
                                                              "(define/procedure f ⊢ text (x) (case x (1 \"one\") (otherwise 2))) (document g (:r (f 1)))")
    , ("a result of kinds stated nowhere",           warnsWith "This case gives a text or a number, stated nowhere"
                                                              "(define/procedure f (x) (case x (1 \"one\") (otherwise 2))) (document g (:r (f 1)))")
    , ("stated as a union, it is not",               warnsWithout "stated nowhere"
                                                              "(define/procedure f (x) (case ⊢ (∪ text number) x (1 \"one\") (otherwise 2))) (document g (:r (f 1)))")
    , ("nor are results of one kind",                warnsWithout "stated nowhere"
                                                              "(define/procedure f (x) (case x (1 \"one\") (otherwise \"2020-01-01T00:00:00Z\"))) (document g (:r (f 1)))")

      -- Stated by the written type around it: an assertion, a constant's type, the case a branch
      -- result is of; never the slot it is passed into
    , ("as against an assertion around it",          warnsWith "This branch gives 2, outside Text"
                                                              "(define/procedure f (<x ⊢ number>) <(case x (1 \"one\") (otherwise 2)) ⊢ text>) (document g (:r (f 1)))")
    , ("an assertion stating a union states it",     warnsWithout "stated nowhere"
                                                              "(define/procedure f (<x ⊢ number>) (to-string <(case x (1 \"one\") (otherwise 2)) ⊢ (∪ text number)>)) (document g (:r (f 1)))")
    , ("as against a constant's type",               warnsWith "This branch gives 2, outside Text"
                                                              "(define/constant c ⊢ text (case 1 (1 \"one\") (otherwise 2))) (document g (:r c))")
    , ("a case in a branch's result, as its case",   warnsWith "This branch gives 2, outside Text"
                                                              "(define/procedure f ⊢ text (<x ⊢ number> <y ⊢ number>) (case x (1 (case y (1 2) (otherwise \"b\"))) (otherwise \"c\"))) (document g (:r (f 2 2)))")
    , ("a case given as an argument, not as the function's result", warnsWithout "outside Text"
                                                              "(define/procedure f ⊢ text (<x ⊢ number>) (to-string (case x (1 2) (otherwise 3)))) (document g (:r (f 1)))")
    ]
    where
    person = "(define/refinement person <p ⊢ (record <type ↦ \"Person\">)> (doc \"A person.\")) "


-- A built-in that answers yes or no about its subject is a relation: a refinement of its first
-- parameter given the rest, its value of the refinement kind, called as before
relations :: Group
relations = Group "Refinements: the built-in relations"
    [ ("a comparison is a refinement",               compilesToJSON "(document g (:a <gt ∈ refinement> :b <gt ∈ procedure> :c <date/before ∈ refinement>))"
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("a procedure is not",                         compilesToJSON "(document g (:a <+ ∈ refinement> :b <++ ∈ procedure>))"
                                                                    "{\"a\": false, \"b\": true}")
    , ("each is called as before",                   compilesToJSON "(document g (:a (gt 3 1) :b (eq \"a\" \"b\") :c (date/after \"2020-01-01T00:00:00Z\" \"2019-01-01T00:00:00Z\")))"
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("size relates an array and its length",       compilesToJSON "(document g (:a (size (make array 1 2) 2) :b (size (make array) 0) :c (size (make array 1) 2)))"
                                                                    "{\"a\": true, \"b\": true, \"c\": false}")
    , ("its subject is an array",                    failsWith "role = ArgumentOf (Primitive \"size\") 1"
                                                              "(document g (:r (size \"ab\" 2)))")
    , ("and it is the array module's",               compilesToJSON "(import std/array) (document g (:r (array/size (make array 1) 1)))"
                                                                    "{\"r\": true}")

      -- In a type, a relation given all but its subject, (gt 1600), is a set
    , ("a section is asserted",                      compilesToJSON "(document g (:r <1700 ⊢ (gt 1600)>))"
                                                                    "{\"r\": 1700}")
    , ("and asked",                                  compilesToJSON "(document g (:a <1700 ∈ (gt 1600)> :b <1580 ∈ (gt 1600)> :c <\"x\" ∈ (gt 1600)>))"
                                                                    "{\"a\": true, \"b\": false, \"c\": false}")
    , ("outside it, the relation's rule",            failsWith "rule = Just \"A number greater than the one given.\""
                                                              "(document g (:r <1580 ⊢ (gt 1600)>))")
    , ("blaming the assertion",                      failsWith "role = Assertion"
                                                              "(document g (:r <1580 ⊢ (gt 1600)>))")
    , ("outside its domain too",                     failsWith "rule = Just \"A number greater than the one given.\""
                                                              "(document g (:r <\"x\" ⊢ (gt 1600)>))")
    , ("as a parameter's type, the caller",          failsWith "role = ArgumentOf (Defined \"y\") 1"
                                                              "(define/procedure y (<n ⊢ (∩ number (gt 1600))>) n) (document g (:r (y 1500)))")
    , ("at a key, with a date",                      failsWith "Key \"begin_of_the_begin\""
                                                              "(define/procedure s ⊢ text (<r ⊢ (record <begin_of_the_begin ↦ (date/after \"2020-01-01T00:00:00Z\")>)>) \"ok\") (document g (:r (s (:begin_of_the_begin \"2019-05-01T00:00:00Z\"))))")
    , ("each relation in a type",                    compilesToJSON "(document g (:a <\"b\" ∈ (eq \"b\")> :b <\"b\" ∈ (neq \"b\")> :c <2 ∈ (leq 2)> :d <\"Amsterdam\" ∈ (text/contains \"dam\")> :e <(make array 1 2) ∈ (array/contains 2)> :f <\"2020-01-01T00:00:00Z\" ∈ (date/before \"2021-01-01T00:00:00Z\")>))"
                                                                    "{\"a\": true, \"b\": false, \"c\": true, \"d\": true, \"e\": true, \"f\": true}")
    , ("size takes a type of lengths",               compilesToJSON "(document g (:a <(make array 1 2) ∈ (size 2)> :b <(make array) ∈ (size (gt 0))> :c <(make array 1) ∈ (size (gt 0))>))"
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("a case branch asks one",                     compilesToJSON "(document g (:r (case 5 ((∈ (gt 3)) \"big\") (otherwise \"small\"))))"
                                                                    "{\"r\": \"big\"}")
    , ("as a comparison heading it does",            compilesToJSON "(document g (:a (case 5 ((gt 3) \"big\") (otherwise \"small\")) :b (case 1 ((gt 3) \"big\") (otherwise \"small\"))))"
                                                                    "{\"a\": \"big\", \"b\": \"small\"}")
    , ("a subject outside its domain takes the next", compilesToJSON "(document g (:r (case \"x\" ((gt 3) \"big\") (otherwise \"not a number\"))))"
                                                                    "{\"r\": \"not a number\"}")
    , ("and with a value named",                     compilesToJSON "(document g (let ($limit 3) (:a (case 5 ((gt limit) \"big\") (otherwise \"small\")) :b (case \"x\" ((gt limit) \"big\") (otherwise \"not a number\")))))"
                                                                    "{\"a\": \"big\", \"b\": \"not a number\"}")
    , ("a parameter's too",                          compilesToJSON "(define/procedure f (<n ⊢ number> <x ⊢ data>) (case x ((gt n) \"big\") (otherwise \"other\"))) (document g (:a (f 3 5) :b (f 3 \"x\")))"
                                                                    "{\"a\": \"big\", \"b\": \"other\"}")
    , ("a value computed is still a call",           compilesToJSON "(document g (:r (let ($limit 3) (case 5 ((gt (+ limit 1)) \"big\") (otherwise \"small\")))))"
                                                                    "{\"r\": \"big\"}")
    , ("which a text subject is refused by",         failsWith "actualRefinement = \"Text\""
                                                               "(document g (:r (let ($limit 3) (case \"x\" ((gt (+ limit 1)) \"big\") (otherwise \"small\")))))")
    , ("a fn named is no value",                     failsWith "is a value written"
                                                               "(document g (let ($f (fn (x) x)) (:a (case 5 ((gt f) \"big\") (otherwise \"small\")))))")
    , ("and only that, never a refinement too",      failsWithout "Unknown refinement"
                                                               "(document g (let ($f (fn (x) x)) (:a (case 5 ((gt f) \"big\") (otherwise \"small\")))))")
    , ("nor a procedure",                            failsWithout "not a refinement"
                                                               "(define/procedure half (<x ⊢ number>) (doc \"d\") x) (define/procedure f (<n ⊢ (gt half)>) (doc \"d\") n) (document g (:a 1))")

      -- What is written, checked where it is
    , ("an unknown relation, with the nearest",      failsWith "Unknown refinement: Gtt"
                                                              "(document g (:r <1 ⊢ (gtt 3)>))")
    , ("a refinement takes its subject alone",       failsWith "IncorrectArity"
                                                              "(define/refinement titled <r ⊢ record> (doc \"t\")) (document g (:r <1 ⊢ (titled 3)>))")
    , ("a procedure is no relation",                 failsWith "'Double' is a function, not a refinement"
                                                              "(define/procedure double (x) (* x 2)) (document g (:r <1 ⊢ (double 3)>))")
    , ("a relation's argument is a value written",   failsWith "A relation's argument in a type is a value written"
                                                              "(document g (:r <1 ⊢ (gt number)>))")
    , ("with as many as it takes",                   failsWith "IncorrectArity"
                                                              "(document g (:r <1 ⊢ (gt 1 2)>))")
    , ("a boolean is a value there like any other",  compilesToJSON "(document g (:a <true ∈ (eq true)> :b <false ∈ (eq true)>))"
                                                                    "{\"a\": true, \"b\": false}")
    , ("as the whole of a signature's type, warned", warnsWith "A boolean, Eq true, is the whole of a type"
                                                              "(define/procedure f (<x ⊢ (eq true)>) x) (document g (:r (f true)))")
    , ("as is a boolean written",                    warnsWith "A boolean, true, is the whole of a type"
                                                              "(define/procedure f (<flag ⊢ true>) flag) (document g (:r (f true)))")
    , ("but not inside a record type",               warnsWithout "is the whole of a type"
                                                              "(define/procedure f (<r ⊢ (record <done ↦ true>)>) r) (document g (:r (f (:done true))))")
    , ("nor in a question",                          warnsWithout "is the whole of a type"
                                                              "(document g (:r <true ∈ true>))")
    , ("a value made is no relation",                failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<x ⊢ (make array)>) x) (document g (:r (f 1)))")
    ]


-- A refinement true by its signature has no body: it is its domain, written bare or in
-- parentheses, and unfolds to it where it is checked, so a value outside it is the
-- refinement's own failure, in the role it is required in, its doc the rule. A body that is
-- true, or a type asked of the subject, is warned of, pointing to the binder.
bodyless :: Group
bodyless = Group "Refinements: body-less, true by their signature"
    [ ("a refinement with no body is its domain",    compilesToJSON (person <> "(document g (:r <(make record :type \"Person\") ⊢ person>))")
                                                                    "{\"r\": {\"type\": \"Person\"}}")
    , ("its subject may be in parentheses",          compilesToJSON "(define/refinement person (<p ⊢ (record <type ↦ \"Person\">)>) (doc \"A person.\")) (document g (:r <(make record :type \"Person\") ⊢ person>))"
                                                                    "{\"r\": {\"type\": \"Person\"}}")
    , ("outside it, the assertion is blamed",        failsWith "role = Assertion"
                                                              (person <> "(document g (:r <(make record :type \"Group\") ⊢ person>))"))
    , ("with its doc as the rule",                   failsWith "rule = Just \"A person.\""
                                                              (person <> "(document g (:r <(make record :type \"Group\") ⊢ person>))"))
    , ("and the trail through its domain",           failsWith "Asks \"person\""
                                                              (person <> "(document g (:r <(make record :type \"Group\") ⊢ person>))"))
    , ("as an argument, the caller",                 failsWith "role = ArgumentOf (Defined \"named\") 1"
                                                              (person <> "(define/procedure named (<p ⊢ person>) 1) (document g (:r (named (make record :type \"Group\"))))"))
    , ("asked, it answers by its domain",            compilesToJSON (person <> "(document g (:a <(make record :type \"Person\") ∈ person> :b <(make record :type \"Group\") ∈ person> :c <1 ∈ person>))")
                                                                    "{\"a\": true, \"b\": false, \"c\": false}")
    , ("a case branch asks it",                      compilesToJSON (person <> "(document g (:r (case (make record :type \"Person\") ((∈ person) \"a person\") (otherwise \"other\"))))")
                                                                    "{\"r\": \"a person\"}")
    , ("asked, it is true in its domain",            compilesToJSON (person <> "(document g (:r <(make record :type \"Person\") ∈ person>))")
                                                                    "{\"r\": true}")
    , ("it may recurse through its domain",          compilesToJSON (nameTree <> "(document g (:r <(make record :type \"Name\" :part (make array (make record :type \"Name\" :content \"Manet\"))) ⊢ name-tree>))")
                                                                    "{\"r\": {\"type\": \"Name\", \"part\": [{\"type\": \"Name\", \"content\": \"Manet\"}]}}")
    , ("and fails on a part outside it",             failsWith "rule = Just \"A Name, whose parts are Names.\""
                                                              (nameTree <> "(document g (:r <(make record :type \"Name\" :part (make array (make record :type \"Name\" :contents \"Manet\"))) ⊢ name-tree>))"))
    , ("an unknown refinement in its domain is named", failsWith "Titeld"
                                                              "(define/refinement t <x ⊢ titeld> (doc \"t\")) (document g (:ok 1))")
    , ("a procedure still needs a body",             failsWith "has no result expression"
                                                              "(define/procedure f (x)) (document g (:ok 1))")
    , ("a body-less refinement is not warned of",    compilesWithoutWarnings (person <> "(document g (:r <(make record :type \"Person\") ⊢ person>))"))

      -- A body that adds nothing to the signature
    , ("a body of true is warned of",                warnsWith "The body of the refinement 'Short' adds nothing to its signature"
                                                              "(define/refinement short (<x ⊢ text>) (doc \"Short.\") true) (document g (:ok 1))")
    , ("a body that is a type is too, as its binder", warnsWith "refinement Painting = Record classified_as -> Value type -> \"HumanMadeObject\""
                                                              "(define/refinement painting (<w ⊢ record>) (doc \"A painting.\") (and <w ∈ (has classified_as)> <w ∈ <type ↦ \"HumanMadeObject\">>)) (document g (:ok 1))")
    , ("has, eq, or and not read as their types",    warnsWith "Record ∖ (Has a ∪ Record type -> \"Group\")"
                                                              "(define/refinement other (<x ⊢ record>) (doc \"Other.\") (not (or (has x a) (∈ x <type ↦ \"Group\">)))) (document g (:ok 1))")
    , ("a text compared is its singleton",           warnsWith "\"print\" ∪ \"painting\""
                                                              "(define/refinement kind (<x ⊢ text>) (doc \"A kind.\") (or (eq x \"print\") (eq x \"painting\"))) (document g (:ok 1))")
    , ("a body computing anything else is not",      warnsWithout "The body of the refinement"
                                                              "(import std/text) (define/refinement short (<x ⊢ text>) (doc \"Short.\") (lt (text/length x) 10)) (document g (:ok 1))")
    , ("nor one asking of another value",            warnsWithout "The body of the refinement"
                                                              "(define/refinement same (<x ⊢ text>) (doc \"Same.\") (eq \"a\" x)) (document g (:ok 1))")
    ]
    where
    person   = "(define/refinement person <p ⊢ (record <type ↦ \"Person\">)> (doc \"A person.\")) "
    nameTree = "(define/refinement name-tree <n ⊢ (∪ (record <type ↦ \"Name\"> <content ↦ text>) (record <type ↦ \"Name\"> <part ↦ (array name-tree)>))> (doc \"A Name, whose parts are Names.\")) "


-- A value outside a requirement is a Refinement Failed, which keeps, as data, what was required,
-- the value given and its kind, the role it was required in, and the trail from the requirement
-- down to the part that failed. Who is blamed is read off the role. These tests read the failure
-- as it is shown, so a field renamed is a test that fails, on purpose.
requirements :: Group
requirements = Group "Refinements: a failure, its role and its trail"
    [ -- The role: an argument, a result, an assertion
      ("an argument's role names the call and the position", failsWith "role = ArgumentOf (Defined \"double\") 1"
                                                              "(define/procedure double (<n ⊢ number>) (* n 2)) (document g (:r (double \"x\")))")
    , ("as a fn's does, unnamed",                     failsWith "role = ArgumentOf Lambda 1"
                                                              "(document g (:r (let ($f (fn (<n ⊢ number>) n)) (f \"x\"))))")
    , ("a result's role names the function",          failsWith "role = ResultOf (Defined \"label\")"
                                                              "(define/procedure label ⊢ number (who) who) (document g (:r (label \"a\")))")
    , ("an assertion's role is itself",               failsWith "role = Assertion"
                                                              "(document g (:a <1 ⊢ text>))")
    , ("the value given is kept with its kind",       failsWith "given = \"Text\", givenKind = Just RText"
                                                              "(define/procedure double (<n ⊢ number>) (* n 2)) (document g (:r (double \"x\")))")

      -- Blame follows from the role, Findler and Felleisen's negative and positive positions
    , ("an argument blames the caller",               blames (R.ArgumentOf (R.Defined "f") 1) R.Caller)
    , ("a result blames the function called",         blames (R.ResultOf (R.Defined "f")) (R.Called (R.Defined "f")))
    , ("an assertion blames itself",                  blames R.Assertion R.Itself)
    , ("as a question does",                          blames R.Asked R.Itself)

      -- The trail: each step the check took into the value, down to the part that failed
    , ("a value that fails as a whole has no trail",  failsWith "trail = []"
                                                              "(document g (:a <1 ⊢ text>))")
    , ("an array's element, counted from 1",          failsWith "stepPart = Element 2, stepType = Named RNumber"
                                                              "(define/procedure f (<xs ⊢ (array number)>) xs) (document g (:r (f (1 \"x\"))))")
    , ("a record's key",                              failsWith "stepPart = Key \"label\", stepType = Named RText"
                                                              "(define/procedure f (<r ⊢ (record :label text)>) r) (document g (:r (f (:label 1))))")
    , ("a key that is missing",                       failsWith "stepPart = Missing \"label\""
                                                              "(define/procedure f (<r ⊢ (record :label text)>) r) (document g (:r (f (:name \"a\"))))")
    , ("the operand of ∩ it is outside",              failsWith "stepPart = Whole, stepType = Named RText"
                                                              "(document g (:a <1 ⊢ (∩ text number)>))")
    , ("and a refinement's body it broke in",         failsWith "stepPart = Body \"broken\""
                                                              "(define/refinement broken (<x ⊢ text>) (doc \"b\") (eq <x ⊢ number> 1)) (document g (:r <\"s\" ⊢ broken>))")

      -- A refinement whose body only asks a type is checked against the type, the trail going on
      -- through it; the trail's end says what was found there
    , ("a refinement that asks a type, through it",   failsWith "stepPart = Asks \"labelled\""
                                                              (labelled <> "(document g (:a <(:label 1) ⊢ labelled>))"))
    , ("down to the part that failed",                failsWith "stepPart = Key \"label\", stepType = Named RText}], found = Just \"Number\""
                                                              (labelled <> "(document g (:a <(:label 1) ⊢ labelled>))"))
    , ("its doc still the rule",                      failsWith "rule = Just \"has a string label\""
                                                              (labelled <> "(document g (:a <(:label 1) ⊢ labelled>))"))
    , ("asked, it is still false",                    compilesToJSON (labelled <> "(document g (:a <(:label 1) ∈ labelled> :b <(:label \"x\") ∈ labelled>))")
                                                                   "{\"a\": false, \"b\": true}")
    , ("and a broken refinement inside it, an error", failsWith "stepPart = Body \"broken\""
                                                              "(define/refinement broken (<x ⊢ text>) (doc \"b\") (eq <x ⊢ number> 1)) (define/refinement holds-broken (<r ⊢ record>) (doc \"h\") <r ∈ (record :k broken)>) (document g (:a <(:k \"s\") ∈ holds-broken>))")
    , ("a failure deep in an array says what it found", failsWith "found = Just \"Text\""
                                                              "(define/procedure f (<xs ⊢ (array number)>) xs) (document g (:r (f (1 \"x\"))))")
    , ("and none without a trail",                    failsWith "trail = [], found = Nothing"
                                                              "(document g (:a <1 ⊢ text>))")

      -- A value that is an error is not outside a type: it passes through a check as itself, so
      -- one mistake is one error, where it was made
    , ("an error in an array is reported once",       importsFailTimes 1 []
                                                              "(define/procedure total ⊢ number (<xs ⊢ (array number)>) (fold xs 0 +)) (document g (:xs (make array <\"a\" ⊢ number>) :r (total xs)))")
    , ("as is one in a record",                       importsFailTimes 1 []
                                                              "(define/procedure k-of ⊢ number (<r ⊢ (record :k number)>) (get r k)) (document g (:rr (:k <\"b\" ⊢ number>) :s (k-of rr)))")
    , ("and one checked as a whole",                  importsFailTimes 1 []
                                                              "(define/procedure f (<n ⊢ number>) n) (document g (:x <\"a\" ⊢ number> :r (f x)))")

      -- A defined refinement: its rule is its doc, and its domain is asked first
    , ("a defined refinement's rule is its doc",      failsWith "rule = Just \"has a title\""
                                                              (titled <> "(document g (:r <(:a 1) ⊢ titled>))"))
    , ("a value outside its domain fails as its argument", failsWith "role = ArgumentOf (Defined \"titled\") 1"
                                                              (titled <> "(document g (:r <1 ⊢ titled>))"))

      -- ∈ asks: outside, the answer is false; a refinement broken in its body is still an error
    , ("∈ is false outside a refinement",             compilesToJSON (titled <> "(document g (:r <(:a 1) ∈ titled>))")
                                                                   "{\"r\": false}")
    , ("and outside its domain",                      compilesToJSON (titled <> "(document g (:r <1 ∈ titled>))")
                                                                   "{\"r\": false}")
    , ("but a broken body is an error, in a union too", failsWith "stepPart = Body \"broken\""
                                                              "(define/refinement broken (<x ⊢ text>) (doc \"b\") (eq <x ⊢ number> 1)) (document g (:r <\"s\" ∈ (∪ broken number)>))")
    ]

    where
    titled = "(define/refinement titled (<r ⊢ record>) (doc \"has a title\") (has r title)) "

    labelled = "(define/refinement labelled (<r ⊢ record>) (doc \"has a string label\") <r ∈ (record :label text)>) "

    blames role party = withTests 1 . property $ R.blame role === party


-- Every level of the built-in tree is a refinement that can be written: value, data and its
-- kinds, function, procedure and refinement. A function keeps its kind from its definition, a
-- built-in being a procedure. A value outside a built-in refinement is drawn in the tree, both
-- marked, unless the two are kinds of data side by side.
kinds :: Group
kinds = Group "Refinements: every level of the tree is written"
    [ ("each function is of its kind",                compilesToJSON (functions <> "(document g (:a1 <double ∈ procedure> :a2 <double ∈ refinement> :a3 <short ∈ refinement> :a4 <short ∈ procedure> :a5 <double ∈ function> :a6 <short ∈ function>))")
                                                                   "{\"a1\": true, \"a2\": false, \"a3\": true, \"a4\": false, \"a5\": true, \"a6\": true}")
    , ("a built-in and a fn are procedures",          compilesToJSON "(document g (:a1 <+ ∈ procedure> :a2 <+ ∈ refinement> :a3 <(fn (x) x) ∈ procedure>))"
                                                                   "{\"a1\": true, \"a2\": false, \"a3\": true}")
    , ("data is what can be written, value everything", compilesToJSON (functions <> "(document g (:a1 <1 ∈ data> :a2 <1 ∈ value> :a3 <double ∈ data> :a4 <double ∈ value> :a5 <\"s\" ∈ function>))")
                                                                   "{\"a1\": true, \"a2\": true, \"a3\": false, \"a4\": true, \"a5\": false}")
    , ("a function outside data fails",               failsWith "expectedRefinement = \"Data\""
                                                              (functions <> "(document g (:a <double ⊢ data>))"))

      -- The kinds are shapes; data is a region, checked through what a sequence holds
    , ("sequence holds the containers",               compilesToJSON "(document g (:a <(make array 1) ∈ sequence> :b <(make record :k 1) ∈ sequence> :c <1 ∈ sequence>))"
                                                                     "{\"a\": true, \"b\": true, \"c\": false}")
    , ("data is checked through a sequence",          compilesToJSON "(document g (:a <(make array 1 (make record :k \"v\")) ∈ data> :b <(make array 1 (make array not)) ∈ data>))"
                                                                     "{\"a\": true, \"b\": false}")
    , ("an array holding a function is an array",     compilesToJSON "(document g (:a <(make array not) ∈ array> :b <(make array not) ∈ sequence>))"
                                                                     "{\"a\": true, \"b\": true}")
    , ("function, both kinds named as one, is warned of", warnsWith "'function' is now written 'procedure, or refinement'"
                                                                    "(define/procedure f (<p ⊢ function>) (doc \"d\") 1) (document g (:a 1))")

      -- A refinement is a set, asked and never called; asks gives its question as a procedure
    , ("asks gives a refinement's question",          compilesToJSON (small <> "(document g (:a (forall (make array 1 2) (asks small)) :b (filter (make array 1 5 2) (asks small))))")
                                                                     "{\"a\": true, \"b\": [1, 2]}")
    , ("a refinement called is refused",              failsWith "'Small' is a refinement, a set of values, and never called."
                                                                (small <> "(document g (:a (small 1)))"))
    , ("asked instead",                               failsWith "Perhaps ask it: 1 \\8712 Small."
                                                                (small <> "(document g (:a (small 1)))"))
    , ("and one given to be called",                  failsWith "Perhaps give the question it asks of each value: fn x => x \\8712 Small."
                                                                (small <> "(document g (:a (forall (make array 1 2) small)))"))
    , ("a refinement parameter called too",           failsWith "Perhaps ask it: x \\8712 P."
                                                                "(define/procedure f (<p ⊢ refinement> <x ⊢ number>) (doc \"d\") (p x)) (document g (:a 1))")
    , ("asks still takes one",                        compilesToJSON (small <> "(document g (:a (forall (make array 1 2) (asks small))))")
                                                                     "{\"a\": true}")
      -- The number tower: natural ⊂ integer ⊂ number, the whole numbers, finite, and those from 0
    , ("integer and natural, the whole numbers",      compilesToJSON "(document g (:a <3 ∈ integer> :b <2.5 ∈ integer> :c <-1 ∈ natural> :d <0 ∈ natural> :e <\"3\" ∈ integer>))"
                                                                     "{\"a\": true, \"b\": false, \"c\": false, \"d\": true, \"e\": false}")
    , ("a fraction is no integer",                    failsWith "actualRefinement = \"a number with a fraction\""
                                                                "(document g (:a <2.5 ⊢ integer>))")
    , ("a negative no natural",                       failsWith "actualRefinement = \"a negative integer\""
                                                                "(document g (:a <-1 ⊢ natural>))")
    , ("each within the one above",                   compilesToJSON "(define/procedure f ⊢ number (<n ⊢ integer>) (doc \"d\") n) (document g (:a (f <4 ⊢ natural>)))"
                                                                     "{\"a\": 4}")

      -- A type variable, Lean's: a, α, a1, α₂, where nothing of its name is bound: value, as checked
    , ("a single letter is a type variable",          compilesToJSON "(define/procedure f ⊢ a (<x ⊢ a>) (doc \"d\") x) (document g (:one (f 1) :two (f \"s\")))"
                                                                     "{\"one\": 1, \"two\": \"s\"}")
    , ("a Greek one too, in an array",                compilesToJSON "(define/procedure f ⊢ (array α) (<xs ⊢ (array α)>) (doc \"d\") xs) (document g (:one (f (make array 1 \"s\"))))"
                                                                     "{\"one\": [1, \"s\"]}")
    , ("a letter and digits, as Lean's strict rule",  compilesToJSON "(define/procedure f ⊢ a1 (<x ⊢ a1>) (doc \"d\") x) (document g (:one (f true)))"
                                                                     "{\"one\": true}")
    , ("or subscripts",                               compilesToJSON "(define/procedure f ⊢ α₂ (<x ⊢ α₂>) (doc \"d\") x) (document g (:one (f true)))"
                                                                     "{\"one\": true}")
    , ("a word is never one",                         failsWith "is named 'Elem'"
                                                                    "(define/procedure f ⊢ elem (<x ⊢ elem>) (doc \"d\") x) (document g (:one (f true)))")
    , ("nor a word between tildes, retired",          failsWith "is named '~element~'"
                                                                    "(define/procedure f ⊢ ~element~ (<x ⊢ ~element~>) (doc \"d\") x) (document g (:one (f true)))")
    , ("a single-letter value bound there is that value", failsWith "RefinementFailed"
                                                                    "(define/procedure f ⊢ number (<n ⊢ number> <m ⊢ n>) (doc \"d\") m) (document g (:one (f 3 4)))")
    , ("a typo of a refinement stays one",            failsWith "Unknown refinement: Titeld"
                                                                "(define/procedure f (<x ⊢ titeld>) (doc \"d\") x) (document g (:one 1))")
    , ("a refinement named as a variable is warned of", warnsWith "The refinement 'P' takes a type variable's name"
                                                                  "(define/refinement p <x ⊢ number> (doc \"d\")) (document g (:one <1 ∈ p>))")
    , ("a variable in no parameter is refused",       failsWith "names the type variable 'a', which no parameter's type names"
                                                                "(define/procedure f ⊢ a (<x ⊢ number>) (doc \"d\") x) (document g (:one (f 1)))")
    , ("one in no result is warned of",               warnsWith "The type variable 'a' of 'f' is in no result"
                                                                "(define/procedure f ⊢ number (<x ⊢ a> <y ⊢ a>) (doc \"d\") 1) (document g (:one (f 1 2)))")
    , ("every one of a refinement's",                 warnsWith "The type variable 'a' of 'same' is in no result"
                                                                "(define/refinement same <x ⊢ a> (<y ⊢ a>) (doc \"d\")) (document g (:one <1 ∈ (same 1)>))")
    , ("one conserved is neither",                    compilesWithoutWarnings "(define/procedure f ⊢ a (<x ⊢ a>) (doc \"d\") x) (document g (:one (f 1)))")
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
                                                                (year <> "(document g (:a <(min (make array 2210 3000)) ⊢ year>))"))
    , ("none outside, the body's",                    failsWith "conservation = Just \"first keeps what its arguments share; they are Year, so its result should be too\""
                                                                (year <> "(define/procedure first ⊢ a (<xs ⊢ (array a)>) (doc \"d\") 3000) (document g (:a <(first (make array 1990)) ⊢ year>))"))
    , ("through a let's binding",                     failsWith "conservation = Just \"min keeps"
                                                                (year <> "(document g (let ($m (min (make array 2210))) (:a <m ⊢ year>)))"))
    , ("a call conserving nothing is plain",          failsWith "conservation = Nothing"
                                                                (year <> "(document g (:a <(+ 2000 500) ⊢ year>))"))
    , ("and a question meets no conservation",        compilesToJSON (year <> "(document g (:a <(min (make array 2210)) ∈ year>))")
                                                                     "{\"a\": false}")
    , ("and is the refinement where a type names it", compilesToJSON "(define/refinement p <x ⊢ (gt 0)> (doc \"d\")) (document g (:one <1 ∈ p> :two <-1 ∈ p>))"
                                                                     "{\"one\": true, \"two\": false}")
    , ("never a branch's head, nor a type",           warnsWithout "a refinement called"
                                                                   (small <> "(document g (:a (case 1 (small \"s\") (otherwise \"o\")) :b <1 ∈ small>))"))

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
                                                              "(define/refinement anything (<x ⊢ value>) (doc \"a\") true) (document g (:a <1 ∈ anything>))")
    , ("but not one over data",                       warnsWithout "declared over value"
                                                              "(define/refinement anything (<x ⊢ data>) (doc \"a\") true) (document g (:a <1 ∈ anything>))")
    ]

    where
    functions = "(define/procedure double (x) x) (define/refinement short (<x ⊢ text>) (doc \"r\") true) "
    small     = "(define/refinement small <n ⊢ number> (doc \"Below 3.\") <n ∈ (lt 3)>) "
    year      = "(define/refinement year <y ⊢ (∩ number (geq 1000) (leq 2100))> (doc \"A year.\")) "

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
