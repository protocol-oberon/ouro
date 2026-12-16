{-# LANGUAGE DataKinds #-}

module Ouro.LanguageTest
( serialisation
, formsAndBuiltins
, returnedFunctions
, recordKeys
, types
, operators
, dates
, durations
, classification
, encoding
, endOfFile
, strings
, stringBuiltins
, logicAndCollections
, conditions
, contexts
, specialFormsAreBindings
, knownGaps
) where

import qualified Data.ByteString           as BS
import           Data.Ouro                 (LinterWarning (..),
                                            SemanticWarning (..),
                                            VocabularyWarning (..),
                                            WarningContext (..), decodeSource,
                                            defaultOptions,
                                            smartWarningCode, validate)
import qualified Data.Ouro.Internal.Duration as D
import           Data.Ouro.Lisp.Eval.Signatures (Signature (..), builtinSignatures)
import qualified Data.Ouro.Refinement.Type as R
import qualified Data.Map.Strict           as Map
import qualified Data.Text                 as T
import qualified Data.Text.Lazy            as TL
import           Hedgehog
import qualified Hedgehog.Gen              as Gen
import qualified Hedgehog.Range            as Range
import           MLUtils                   (compilesToJSON,
                                            compilesWithoutWarnings, emitsExactly,
                                            failsWith, failsWithout, importsFailAt,
                                            warnsWith, warnsWithout)
import           Utils                     (fixedGap, fixture, readSourceFile,
                                            shouldCompileTo)
import qualified Utils                     as Lisp


-- Only attribute pairs and elements reach the output. Functions, built-ins and other
-- compile-time values must be used up before then, or the graph does not compile.
serialisation :: Group
serialisation = Group "Serialisation: only values reach the output"
    [ -- A Number is written as JavaScript writes it: whole, or in plain decimal, between 10^-7 and 10^21
      ("a whole number is written whole",           Lisp.compilesToJSON "(document g (:a 9999999 :b 10000000 :c 123456789 :d -42))"
                                                                   "{\"a\": 9999999, \"b\": 10000000, \"c\": 123456789, \"d\": -42}")
    , ("a fraction in plain decimal",               compilesToJSON "let g : Document =\n  a = 0.00001\n  b = 0.1\n  c = 0.1 + 0.2\n  d = 2.5\n"
                                                                   "{\"a\": 0.00001, \"b\": 0.1, \"c\": 0.30000000000000004, \"d\": 2.5}")
    , ("and beyond that range in scientific notation", compilesToJSON "let g : Document =\n  a = 1000000000000000000000.0\n  b = 0.00000001\n"
                                                                   "{\"a\": 1.0e21, \"b\": 1.0e-8}")
    , ("a let-bound fn is not output",              compilesToJSON "let g : Document =\n  r = f 1\n  where f = fn x => x\n"
                                                                   "{\"r\": 1}")
    , ("a fn as an attribute value is an error",    failsWith "a procedure"
                                                              "let g : Document =\n  f = fn x => x\n")
    , ("a fn bound and output is still an error",   failsWith "a procedure"
                                                              "let g : Document =\n  f = f\n  r = f 1\n  where f = fn x => x\n")
    , ("a returned fn is an error",                 failsWith "a procedure"
                                                              "let mk = fn x => x\nlet g : Document =\n  r = mk\n")
    , ("a named function as a value is an error",   failsWith "a procedure"
                                                              "let inc x = x + 1\nlet g : Document =\n  r = inc\n")
    , ("a fn inside an array is an error",          failsWith "expectedType = \"data\""
                                                              "let g : Document =\n  r = [ (fn x => x) ]\n")
    , ("a fn as the graph is an error",             failsWith "expectedType = \"data\""
                                                              "let g : Document =\n  fn x => x\n")
    , ("a built-in as a value is an error",         failsWith "a built-in procedure"
                                                              "let g : Document =\n  r = (+)\n")
    , ("reported at the value",                     importsFailAt "TYP0000" ("inline-test", 2, 7) ["expectedType = \"data\""] []
                                                              "let g : Document =\n  f = (+)\n")
    , ("in an array too",                           Lisp.importsFailAt "TYP0000" ("inline-test", 2, 12) ["expectedType = \"data\""] []
                                                              "(document g\n  (:f (1 2 +)))")
    , ("but bound, it is called as any function",   compilesToJSON "let g : Document =\n  r = add 1 2\n  where add = (+)\n"
                                                                   "{\"r\": 3}")
    , ("a fn spliced by inlay is an error",         failsWith "a procedure"
                                                              "let mk =\n  f = fn x => x\nlet g : Document =\n  a = 1\n  include mk\n")
    , ("let bindings are not output",               compilesToJSON "let g : Document =\n  shown = hidden\n  where hidden = 1\n"
                                                                   "{\"shown\": 1}")

      -- A function where a value belongs says how it is called, with its parameters' names.
      -- This fixed the function hint of gap 10, which suggested (name! args).
    , ("in an array, how to call it",               failsWith "Perhaps call it: (inc x)."
                                                              "let inc x = x + 1\nlet g : Document =\n  r = [ inc ]\n")
    , ("as an attribute value",                     failsWith "Perhaps call it: (inc x)."
                                                              "let inc x = x + 1\nlet g : Document =\n  r = inc\n")
    , ("as an argument with a property",            failsWith "This value is a function: perhaps call it, (mk x)."
                                                              "let f (r : Record) : Record = r\nlet mk x =\n  a = x\nlet g : Document =\n  r = f mk\n")
    , ("a pattern parameter is shown as (...)",     Lisp.failsWith "Perhaps call it: (f (...) c)."
                                                              "(define/procedure f ((?a ?b) c) a) (document g (:r (array f)))")
    , ("a built-in has no names to show",           failsWith "Perhaps call it with its arguments."
                                                              "let g : Document =\n  r = [ len ]\n")
    , ("nor has an anonymous fn",                   failsWith "Perhaps call it with its arguments."
                                                              "let g : Document =\n  r = [ (fn x => x) ]\n")
    , ("which has no call to show",                 failsWithout "(fn"
                                                                 "let g : Document =\n  r = fn x => x\n")
    , ("the call is shown on a wrong arity",        failsWith "It is called (aat id label)."
                                                              "let aat id label = 1\nlet g : Document =\n  r = aat 1\n")
    , ("and to a function of none",                 failsWith "It is called (c)."
                                                              "let c = 1\nlet g : Document =\n  r = c 1\n")

      -- The rest of gap 10's stale wording, fixed
    , ("get's missing key: the record has no such attribute", failsWith "The Record has no attribute 'b'.\""
                                                              "let g : Document =\n  r = get p b\n  where p = (a = 1)\n")
    , ("+ joins its operands of one kind",          failsWith "expectedType = \"two numbers, two strings or two arrays\""
                                                              "let g : Document =\n  r = \"Type \" + 1\n")
    , ("and joining a number to a text, a hint",    failsWith "Perhaps make the number a text first, to_string n."
                                                              "let g : Document =\n  r = \"Type \" + 1\n")
    , ("subtraction takes two numbers",             failsWith "role = ArgumentOf (Primitive \"-\") 1"
                                                              "let g : Document =\n  r = \"a\" - 1\n")
    , ("a $ name may be a special form's",          compilesToJSON "let g : Document =\n  r = get\n  where get = 1\n"
                                                                   "{\"r\": 1}")
    , ("and so may a key",                          compilesToJSON "let g : Document =\n  case = 1\n"
                                                                   "{\"case\": 1}")

      -- A removed form's name is free, as a key or a binding (gap 42, fixed); a call of one is
      -- reported with its replacement, unless a binding of the name shadows it, as in Scheme
    , ("a removed form's name is a key",            compilesToJSON "let g : Document =\n  a =\n    attr   = 1\n    nth    = 2\n    define = 3\n    defun  = 4\n"
                                                                   "{\"a\": {\"attr\": 1, \"nth\": 2, \"define\": 3, \"defun\": 4}}")
    , ("and a binding",                             compilesToJSON "let g : Document =\n  r = attr + defun\n  where attr  = 1\n        defun = 2\n"
                                                                   "{\"r\": 3}")
    , ("whose call is the binding's",               failsWith "'nth' is also a special form, which a binding of the same name shadows"
                                                              "let g : Document =\n  r = nth 0 [ 1 | 2 ]\n  where nth = 1\n")

      -- Pinned limits: the call is shown by the function's own name, not as it was qualified,
      -- and a function inside an array is reported at the graph, where its position is lost
    , ("the name is unqualified",                   failsWith "Perhaps call it: (aat id label)."
                                                              "import linked_art/base\nlet g : Document =\n  r = [ base/aat ]\n")
    , ("an array's function is placed at its key",  importsFailAt "TYP0000" ("inline-test", 3, 7) ["The value at 'r[0]' is a function"] []
                                                                   "import linked_art/base\nlet g : Document =\n  r = [ base/aat ]\n")
    ]


-- The behaviour of the special forms and built-ins, as documented in the specification
formsAndBuiltins :: Group
formsAndBuiltins = Group "Special forms and built-ins"
    [ ("insert an attribute pair into a record",    Lisp.compilesToJSON "(document g (:r (insert (:a 2) 0 :k 1)))"
                                                                   "{\"r\": {\"k\": 1, \"a\": 2}}")
    , ("insert counts negative indexes from the end", Lisp.compilesToJSON "(document g (:r (insert (1 2 3) -1 4)))"
                                                                   "{\"r\": [1, 2, 4, 3]}")
    , ("get indexes an Array",                      Lisp.compilesToJSON "(document g (:r (get (1 2 3) -1) :s (get (1 2 3) 0)))"
                                                                   "{\"r\": 3, \"s\": 1}")
    , ("nth is replaced by get",                    failsWith "has been replaced by get"
                                                              "let g : Document =\n  r = nth 0 [ 1 | 2 ]\n")
    , ("get walks a path of keys",                  compilesToJSON "let g : Document =\n  p = p\n  v = get p q r\n  where p = (q = (r = 5))\n"
                                                                   "{\"p\": {\"q\": {\"r\": 5}}, \"v\": 5}")
    , ("a record pattern binds the rest",           Lisp.compilesToJSON "(document g (:r (case (:a 1 :b 2 :c 3) ((:a ?first ?..others) (:x first :y others)) (otherwise 0))))"
                                                                   "{\"r\": {\"x\": 1, \"y\": {\"b\": 2, \"c\": 3}}}")
    , ("empty records and arrays",                  compilesToJSON "let g : Document =\n  r = (empty :: Record)\n  s = [ ]\n  t = [ ]\n"
                                                                   "{\"r\": {}, \"s\": [], \"t\": []}")
    , ("array makes an array headed by a variable",  compilesToJSON "let g : Document =\n  r = [ x | x ]\n  where x = 1\n"
                                                                   "{\"r\": [1, 1]}")
    , ("a form headed by a variable is a call",     failsWith "not a function"
                                                              "let g : Document =\n  r = x x\n  where x = 1\n")
    , ("a remote context",                          compilesToJSON "let g : Document =\n  @context = \"https://linked.art/ns/v1/linked-art.json\"\n  a        = 1\n"
                                                                   "{\"@context\": \"https://linked.art/ns/v1/linked-art.json\", \"a\": 1}")
    , ("a local vocab directive",                   compilesToJSON "let g : Document =\n  @context =\n    @vocab = \"https://example.org/\"\n  a        = 1\n"
                                                                   "{\"@context\": {\"@vocab\": \"https://example.org/\"}, \"a\": 1}")
    , ("thru extends days to their last second",    compilesToJSON "let g : Document =\n  end = start + thru (days 1)\n  where start = \"2020-01-01T00:00:00Z\" :: Date\n"
                                                                   "{\"end\": \"2020-01-02T23:59:59Z\"}")
    , ("thru (years 0) ends the current year",      compilesToJSON "let g : Document =\n  end = start + thru (years 0)\n  where start = \"2020-03-01T00:00:00Z\" :: Date\n"
                                                                   "{\"end\": \"2020-12-31T23:59:59Z\"}")
    , ("len counts an array's elements",            compilesToJSON "let g : Document =\n  a = len [ 1 | [ 2 | 3 ] | (k = 4) ]\n  b = len [ ]\n  c = len [ ]\n"
                                                                   "{\"a\": 3, \"b\": 0, \"c\": 0}")
    , ("and a string's characters",                 compilesToJSON "let g : Document =\n  a = len \"Amsterdam\"\n  b = len \"Málaga\"\n  c = len \"\"\n"
                                                                   "{\"a\": 9, \"b\": 6, \"c\": 0}")
    , ("len of a record is a type error",           failsWith "role = ArgumentOf (Primitive \"len\") 1"
                                                              "let g : Document =\n  r = len (a = 1)\n")
    , ("a URI is its string, so len counts it",     compilesToJSON "let g : Document =\n  r = len (\"https://a.org/x\" :: Uri)\n"
                                                                   "{\"r\": 15}")
    , ("len takes one argument",                    failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = len [ 1 ] [ 2 ]\n")
    , ("len is an ordinary function value",         compilesToJSON "let g : Document =\n  r = map [ \"ab\" | [ 1 | 2 | 3 ] ] len\n"
                                                                   "{\"r\": [2, 3]}")
    , ("a comparison takes two operands",           compilesToJSON "let g : Document =\n  a = 1 == 1\n  b = 1 != 2\n"
                                                                   "{\"a\": true, \"b\": true}")
    , ("so three are an arity error",               failsWith "eq takes two operands, a == b. For more, fold them"
                                                              "let g : Document =\n  r = eq 1 1 1\n")
    , ("as for arithmetic",                         failsWith "(+) takes two operands, a + b. For more, fold them: fold [a | b | c] start (+)."
                                                              "let g : Document =\n  r = (+) 1 2 3\n")

      -- min and max, of one Array
    , ("min and max of an Array",                   compilesToJSON "let g : Document =\n  lower = min weights\n  upper = max weights\n  where weights = [ 3.72 | 3.36 | 4.19 | 3.12 ]\n"
                                                                   "{\"lower\": 3.12, \"upper\": 4.19}")
    , ("several Numbers are written as one Array",  compilesToJSON "let g : Document =\n  a = min [ 3 | 1 | 2 ]\n  b = max [ 3 | 1 | 2 ]\n  d = max [ 7 ]\n"
                                                                   "{\"a\": 1, \"b\": 3, \"d\": 7}")
    , ("not as the Numbers themselves",             failsWith "min xs takes one Array of Numbers"
                                                              "let g : Document =\n  r = min 3 1 2\n")
    , ("nor as one Number",                         failsWith "role = ArgumentOf (Primitive \"min\") 1"
                                                              "let g : Document =\n  r = min 5\n")
    , ("there is no smallest of nothing",           failsWith "at least one Number"
                                                              "let g : Document =\n  r = min [ ]\n")
    , ("min and max compare Numbers only",          failsWith "role = ArgumentOf (Primitive \"max\") 1"
                                                              "let g : Document =\n  r = max [ 1 | \"2\" ]\n")
    , ("they are function values",                  compilesToJSON "let g : Document =\n  r = map [ [ 1 | 2 ] | [ 5 | 3 ] ] max\n"
                                                                   "{\"r\": [2, 5]}")
    , ("whose arguments are checked as a call's",   failsWith "role = ArgumentOf (Primitive \"max\") 1"
                                                              "let g : Document =\n  r = map [ 1 ] max\n")
    , ("#string asserts a string",                  failsWith "expectedRefinement = \"Text\", actualRefinement = \"Number\""
                                                              "let g : Document =\n  a = 1 :: Text\n")
    , ("recursion is an error",                     failsWith "a recursive function call"
                                                              "let f n = f n\nlet g : Document =\n  r = f 1\n")
    , ("so is mutual recursion",                    failsWith "a recursive function call"
                                                              "let f n = h n\nlet h n = f n\nlet g : Document =\n  r = f 1\n")
    , ("and a function applied to itself",          failsWith "a recursive function call"
                                                              "let w x = x x\nlet g : Document =\n  r = w w\n")
    , ("a fn too, with no name to recurse by",      failsWith "a recursive function call"
                                                              "let g : Document =\n  r = w w\n  where w = fn x => x x\n")
    , ("and through map",                           failsWith "a recursive function call"
                                                              "let g : Document =\n  r = w w\n  where w = fn x => map [ x ] (fn y => y y)\n")
    , ("Ouro has no brackets",                      Lisp.failsWith "Ouro has no brackets: an array is written in parentheses"
                                                              "(document g (:a [1 2]))")
    , ("nor a closing one",                         Lisp.failsWith "Ouro has no brackets: an array is written in parentheses"
                                                              "(document g (:a 1]))")

    -- (attr key value) was removed: an attribute pair is written ':key value', and a key is
    -- never computed. This also removed gap 5, a computed key dropped inside a record.
    , ("attr is removed",                           failsWith "The (attr key value) form has been removed"
                                                              "let g : Document =\n  r = attr \"k\" 1\n")
    , ("so is attr inside a record",                Lisp.failsWith "The (attr key value) form has been removed"
                                                              "(document g (let ($k \"key\") (:a 1 (attr k 2))))")
    , ("and inside an array",                       failsWith "The (attr key value) form has been removed"
                                                              "let g : Document =\n  r = [ attr \"k\" 1 ]\n")
    , ("insert takes a written attribute pair",     Lisp.compilesToJSON "(document g (:r (insert (:id \"1\" :type \"Person\") 2 :_label \"Proust\")))"
                                                                   "{\"r\": {\"id\": \"1\", \"type\": \"Person\", \"_label\": \"Proust\"}}")

    -- (and a b) is true when both operands are, and (or a b) when one is; (all array) and
    -- (any array) are the n-ary and and or. Each stops at the operand that decides it, and
    -- checks every operand it reaches as a #boolean
    , ("and is true when both operands are",        compilesToJSON "let g : Document =\n  a = true and true\n  b = true and false\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("or is true when one operand is",            compilesToJSON "let g : Document =\n  a = false or true\n  b = false or false\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("and takes two operands",                    Lisp.failsWith "and takes two operands, (and a b), and was given 1."
                                                              "(document g (:r (and true)))")
    , ("with the n-ary form as the hint",           Lisp.failsWith "all [a | b | c] is true when every condition is"
                                                              "(document g (:r (and true true true)))")
    , ("and so does or",                            Lisp.failsWith "or takes two operands, (or a b), and was given 0."
                                                              "(document g (:r (or)))")
    , ("all is true when every element is",         compilesToJSON "let g : Document =\n  a = all [ true | true | true ]\n  b = all [ true | false | true ]\n  c = all [ ]\n"
                                                                   "{\"a\": true, \"b\": false, \"c\": true}")
    , ("any is true when one element is",           compilesToJSON "let g : Document =\n  a = any [ false | true | false ]\n  b = any [ false | false ]\n  c = any [ ]\n"
                                                                   "{\"a\": true, \"b\": false, \"c\": false}")
    , ("all written in place stops at the first false", compilesToJSON "let g : Document =\n  r = all [ has r year | get r year > 1600 ]\n  where r = (x = 1)\n"
                                                                       "{\"r\": false}")
    , ("any written in place stops at the first true", compilesToJSON "let g : Document =\n  r = any [ true | get [ ] 5 ]\n"
                                                                      "{\"r\": true}")
    , ("a list is written in place",                compilesToJSON "let g : Document =\n  r = all [ a | get [ ] 5 ]\n  where a = false\n"
                                                                   "{\"r\": false}")
    , ("an Array given another way is read whole",  Lisp.compilesToJSON "(document g (let ($conds (true false)) (:a (all conds) :b (any conds) :c (any (map (1 2) (gt ? 1))))))"
                                                                   "{\"a\": false, \"b\": true, \"c\": true}")
    , ("its elements must be Booleans",             failsWith "expectedRefinement = \"Boolean\", actualRefinement = \"Number\""
                                                              "let g : Document =\n  r = all conds\n  where conds = [ true | 1 ]\n")
    , ("and so must a written element",             failsWith "expectedRefinement = \"Boolean\", actualRefinement = \"Number\""
                                                              "let g : Document =\n  r = all [ 1 ]\n")
    , ("all takes one Array",                       failsWith "all is written (all array): one Array of Booleans."
                                                              "let g : Document =\n  r = all true false\n")
    , ("\8896 and \8897 are all and any",           compilesToJSON "let g : Document =\n  a = all [ true | true ]\n  b = any [ false | true ]\n"
                                                                   "{\"a\": true, \"b\": true}")
    , ("and stops at the first false",              compilesToJSON "let g : Document =\n  r = false and get [ ] 5\n  s = false and 1\n"
                                                                   "{\"r\": false, \"s\": false}")
    , ("or stops at the first true",                compilesToJSON "let g : Document =\n  r = true or get [ ] 5\n"
                                                                   "{\"r\": true}")
    , ("an operand must be a #boolean",             failsWith "expectedRefinement = \"Boolean\", actualRefinement = \"Number\""
                                                              "let g : Document =\n  r = true and 1\n")
    , ("or checks its operands too",                failsWith "expectedRefinement = \"Boolean\", actualRefinement = \"Number\""
                                                              "let g : Document =\n  r = 1 or true\n")
    , ("and and or combine comparisons",            compilesToJSON "let g : Document =\n  r = 2 > 1 and (\"a\" == \"b\" or \"a\" == \"a\")\n"
                                                                   "{\"r\": true}")
    , ("and and or take holes",                     Lisp.compilesToJSON "(document g (:r (let ($f (and ? true)) (f false)) :s (map (true false) (or ? false))))"
                                                                   "{\"r\": false, \"s\": [true, false]}")
    , ("and and or are threading steps",            Lisp.compilesToJSON "(document g (:r (-> true (and false)) :s (-> false (or true))))"
                                                                   "{\"r\": false, \"s\": true}")
    , ("and cannot name a function",                Lisp.failsWith "'and' is read by its syntax before any name is bound"
                                                              "(define/procedure and (x) x) (document g (:r (and 1)))")
    , ("nor can or",                                Lisp.failsWith "'or' is read by its syntax before any name is bound"
                                                              "(define/procedure or (x) x) (document g (:r 1))")
    , ("and and or guard an index",                 compilesToJSON "let g : Document =\n  featured = len tags > 0 and get tags 0 == \"featured\"\n  listed   = len tags == 0 or get tags 0 == \"listed\"\n  where tags = [ ]\n"
                                                                   "{\"featured\": false, \"listed\": true}")
    , ("a chain of comparisons is all over its pairs", compilesToJSON "let g : Document =\n  r = all [ 2 < 1 | 1 < get [ ] 5 ]\n"
                                                                       "{\"r\": false}")

      -- (fold array init f): a left fold, f called on the running value and each element
    , ("fold reduces an Array from a start",        compilesToJSON "let g : Document =\n  a = fold [ 1 | 2 | 3 ] 0 (+)\n  b = fold [ 2 | 3 | 4 ] 1 ( * )\n  c = fold [ ] 7 (+)\n"
                                                                   "{\"a\": 6, \"b\": 24, \"c\": 7}")
    , ("it goes from the left",                     compilesToJSON "let g : Document =\n  r = fold [ 1 | 2 | 3 ] 10 (-)\n"
                                                                   "{\"r\": 4}")
    , ("its function takes the running value first", compilesToJSON "let g : Document =\n  r = fold [ \"a\" | \"b\" ] \"\" (fn s x => s + x)\n"
                                                                     "{\"r\": \"ab\"}")
    , ("it builds a record",                        compilesToJSON "import std/record\nlet g : Document =\n  r = fold [ 1 | 2 ] (type = \"Set\") (fn set n => record/adjoin set (member = n))\n"
                                                                   "{\"r\": {\"type\": \"Set\", \"member\": [1, 2]}}")
    , ("it is a threading step",                    Lisp.compilesToJSON "(document g (:r (-> (1 2 3) (map (* ? 2)) (fold 0 +))))"
                                                                   "{\"r\": 12}")
    , ("it takes a hole",                           Lisp.compilesToJSON "(document g (let ($sum (fold ? 0 +)) (:r (sum (4 5)))))"
                                                                   "{\"r\": 9}")
    , ("its function takes two arguments",          failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = fold [ 1 | 2 ] 0 (fn x => x)\n")
    , ("fold needs a function",                     failsWith "a function to fold with"
                                                              "let g : Document =\n  r = fold [ 1 | 2 ] 0 1\n")
    , ("fold needs an Array",                       failsWith "an Array to fold"
                                                              "let g : Document =\n  r = fold 5 0 (+)\n")
    , ("fold is written with three",                failsWith "fold is written fold xs init f"
                                                              "let g : Document =\n  r = fold [ 1 | 2 ] (+)\n")
    , ("an error stops it",                         failsWith "Index"
                                                              "let g : Document =\n  r = fold [ 1 | 2 ] 0 (fn s x => s + get [ ] 5)\n")
    ]


-- Functions are not curried: a call supplies exactly the declared arguments. A function
-- can return a fn, which is called by binding it with let; ((f ...) ...) is an array.
returnedFunctions :: Group
returnedFunctions = Group "Functions: arity and returned functions"
    [ ("functions are not curried",                 failsWith "IncorrectArity"
                                                              "let add a b = a + b\nlet g : Document =\n  r = add 1\n")
    , ("a returned fn is called through let",       Lisp.compilesToJSON "(define/procedure greet () (fn () \"hello\")) (document g (let ($f (greet)) (:r (f))))"
                                                                   "{\"r\": \"hello\"}")
    , ("currying by hand, through let",             compilesToJSON "let adder n = fn x => n + x\nlet g : Document =\n  r = inc 2\n  where inc = adder 1\n"
                                                                   "{\"r\": 3}")
    , ("a form headed by a call is an array",       compilesToJSON "let one = 1\nlet g : Document =\n  r = [ one ]\n"
                                                                   "{\"r\": [1]}")
    , ("so ((f x) y) does not call the result",     failsWith "a procedure"
                                                              "let adder n = fn x => n + x\nlet g : Document =\n  r = [ adder 1 | 2 ]\n")

      -- A sequence holds any value: a record of closures is a handle, carried and used as any
      -- record is, and refused only where a document writes it, data being what is written
    , ("a record of closures is a handle",          compilesToJSON (handle <> "let g : Document =\n  a = apply_inc (ops 2) 3\n")
                                                                   "{\"a\": 5}")
    , ("a record, a sequence, and no data",         compilesToJSON (handle <> "let g : Document =\n  a = ops 2 ∈ Record\n  b = ops 2 ∈ Sequence\n  c = ops 2 ∈ Data\n")
                                                                   "{\"a\": true, \"b\": true, \"c\": false}")
    , ("which a document does not write",           Lisp.importsFailAt "TYP0000" ("inline-test", 3, 7) ["expectedType = \"data\""] []
                                                              (handleLisp <> "\n(document g\n  (:a (ops 2)))"))
    , ("an array holds one too",                    compilesToJSON "let g : Document =\n  a = fs ∈ Array\n  b = fs ∈ Data\n  where fs = [ 1 | not ]\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("a value holding an error is that error, asked", failsWithout "\"a\": true"
                                                                 "let g : Document =\n  a = (k = \"x\" + 1) ∈ Record\n")
    ]
    where
    handle = "let ops (n : Number) =\n  doc \"d\"\n  inc = fn x => x + n\n"
          <> "let apply_inc (r : Record inc -> ?f ..) (x : Number) =\n  doc \"d\"\n  f x\n"
    handleLisp = "(define/procedure ops (<n ⊢ number>) (doc \"d\") (make record :inc (fn (x) (+ x n)))) "
          <> "(define/procedure apply-inc (<r ⊢ (record <inc ↦ ?f>)> <x ⊢ number>) (doc \"d\") (f x)) "


-- A key appears once in a record. Inlays are layers: a later inlay overrides an earlier
-- one, and an attribute pair written in the record overrides both, whatever the order. insert and
-- replace-at cannot duplicate a key.
recordKeys :: Group
recordKeys = Group "Records: each key once"
    [ ("a key written twice is an error",           failsWith "is written twice"
                                                              "let g : Document =\n  a = 1\n  a = 2\n")
    , ("also in a nested record",                   failsWith "is written twice"
                                                              "let g : Document =\n  x =\n    a = 1\n    a = 2\n")
    , ("two contexts are an error",                 failsWith "The key '@context' is written twice"
                                                              "let g : Document =\n  @context = \"https://x.org/c.json\"\n  @context = \"https://y.org/c.json\"\n  a        = 1\n")
    , ("a written attribute pair wins over an inlaid one", compilesToJSON (base <> "let g : Document =\n  type = \"Mine\"\n  include base\n")
                                                                   "{\"type\": \"Mine\", \"id\": \"1\"}")
    , ("whatever the order",                        compilesToJSON (base <> "let g : Document =\n  include base\n  type = \"Mine\"\n")
                                                                   "{\"id\": \"1\", \"type\": \"Mine\"}")
    , ("a key is never looked up, written or inlaid", failsWith "is a key of a record around it"
                                                                   (base <> "let g : Document =\n  type = \"Mine\"\n  r    = type\n  include base\n"))
    , ("a later inlay overrides an earlier one",    compilesToJSON "let a =\n  k = 1\n  j = 1\nlet b =\n  k = 2\nlet g : Document =\n  x = 0\n  include a\n  include b\n"
                                                                   "{\"x\": 0, \"j\": 1, \"k\": 2}")
    , ("a written attribute pair settles two inlays", compilesToJSON "let a =\n  k = 1\nlet b =\n  k = 2\nlet g : Document =\n  k = 3\n  include a\n  include b\n"
                                                                   "{\"k\": 3}")
    , ("insert cannot add an existing key",         Lisp.failsWith "already has an attribute"
                                                              "(document g (:r (insert (:a 1) 0 :a 9)))")
    , ("replace-at can keep the attribute pair's own key", Lisp.compilesToJSON "(document g (:r (replace-at (:a 1 :b 2) 0 :a 9)))"
                                                                   "{\"r\": {\"a\": 9, \"b\": 2}}")
    , ("replace-at cannot duplicate another key",   Lisp.failsWith "already has an attribute"
                                                              "(document g (:r (replace-at (:a 1 :b 2) 0 :b 9)))")

      -- A key is its value's: a key with none is an error, and a compact IRI is one key
    , ("a key followed by a key has no value",      Lisp.importsFailAt "SYN0011" ("inline-test", 1, 14) ["valuelessKey = \"a\"", "followedBy = \"the key ':b'\"", "The key ':a' has no value"] []
                                                                  "(document g (:a :b 1 :y 2))")
    , ("so does a key at the end of its form",      Lisp.importsFailAt "SYN0011" ("inline-test", 1, 19) ["valuelessKey = \"b\"", "the end of its form"] []
                                                                  "(document g (:a 1 :b))")
    , ("a key alone in its form",                   Lisp.importsFailAt "SYN0011" ("inline-test", 1, 14) ["valuelessKey = \"a\"", "the end of its form"] []
                                                                  "(document g (:a))")
    , ("a compact IRI is one key",                  compilesToJSON "let g : Document =\n  crm:P2_has_type = \"x\"\n  y               = 2\n"
                                                                   "{\"crm:P2_has_type\": \"x\", \"y\": 2}")
    , ("a compact IRI key is no binding either",    Lisp.failsWith "is a key of a record around it"
                                                                   "(document g (:crm:P2_has_type \"x\" :v crm:P2_has_type))")
    , ("a path can name a compact IRI key",         Lisp.compilesToJSON "(document g (let ($r (:crm:P2_has_type \"x\")) (:v (get r crm:P2_has_type))))"
                                                                   "{\"v\": \"x\"}")
    , ("a keyword key still starts with @",         compilesToJSON "let g : Document =\n  @context =\n    @vocab = \"https://example.org/\"\n  a        = 1\n"
                                                                   "{\"@context\": {\"@vocab\": \"https://example.org/\"}, \"a\": 1}")
    ]

    where
    base = "let base =\n  type = \"Base\"\n  id   = \"1\"\n"


-- The type rules as they are: values carry their types, built-ins check them, and nothing
-- is converted implicitly. Arrays are like JSON arrays: their elements can be of any type.
-- Several rules here are under review (equality across types, ordering, extending URIs);
-- a change to one flips its test.
types :: Group
types = Group "Types: the rules as they are"
    [ -- The built-in properties, by their full names
      ("every built-in property, by its full name", compilesToJSON "let twice (f : Function) (n : Number) : Number = f (f n)\nlet g : Document =\n  s = \"a\" :: Text\n  n = twice (fn (x : Number) => x * 2) 1\n  b = true :: Boolean\n  r = (a = 1) :: Record\n  a = [ 1 ] :: Array\n  e = [ ]\n  o = (empty :: Record)\n"
                                                                   "{\"s\": \"a\", \"n\": 4, \"b\": true, \"r\": {\"a\": 1}, \"a\": [1], \"e\": [], \"o\": {}}")
    , ("#str is not a refinement: #string is",      failsWith "Unknown refinement: Str"       "let g : Document =\n  r = \"a\" :: Str\n")
    , ("#num is not a refinement: #number is",      failsWith "Unknown refinement: Num"       "let g : Document =\n  r = 1 :: Num\n")
    , ("#bool is not a refinement: #boolean is",    failsWith "Unknown refinement: Bool"      "let g : Document =\n  r = true :: Bool\n")
    , ("#rec is not a refinement: #record is",      failsWith "Unknown refinement: Rec"       "let g : Document =\n  r = (a = 1) :: Rec\n")
    , ("#arr is not a refinement: #array is",       failsWith "Unknown refinement: Arr"       "let g : Document =\n  r = [ 1 ] :: Arr\n")
    , ("#fn is not a refinement: #function is",     failsWith "Unknown refinement: Fn"        "let g : Document =\n  r = 1 :: Fn\n")
      -- Ouro has no null: absence is a key left out, or a statement of why
    , ("Ouro has no null",                          Lisp.failsWith "Ouro has no null: leave the attribute out, or state why the value is absent"
                                                              "(document g (:r null))")
    , ("it is reported where it is written",        Lisp.failsWith "line 1, col 17"
                                                              "(document g (:r null))")
    , ("in an array too",                           Lisp.failsWith "Ouro has no null"
                                                              "(document g (:r (1 null)))")
    , ("and null is no name",                       Lisp.failsWith "Ouro has no null"
                                                              "(define/procedure null (x) x) (document g (:r 1))")
    , ("#rec-empty is not a value: #record-empty is", Lisp.failsWith "Unknown refinement: Rec-Empty" "(document g (:r #rec-empty))")
    , ("#arr-empty is not a value: #array-empty is", Lisp.failsWith "Unknown refinement: Arr-Empty" "(document g (:r #arr-empty))")
      -- A property defined in Ouro is read by its whole name, qualified or not; one the module does not define is unknown, at its tag
    , ("a refinement the module does not define is unknown", importsFailAt "SYN0000" ("inline-test", 2, 25) ["Unknown refinement: Titled"] []
                                                                     "let g : Document =\n  r = (_label = \"A\") :: Titled\n")
    , ("an imported one is read through its import", importsFailAt "SCP0007" ("inline-test", 2, 25) ["This file imports nothing"] []
                                                                     "let g : Document =\n  r = (_label = \"A\") :: people/Titled\n")
    , ("a name that does not begin with a letter is no refinement", Lisp.failsWith "Unknown refinement: #1st" "(document g (:r #1st 1))")
      -- Arrays
    , ("an array may mix types",                    compilesToJSON "let g : Document =\n  r = [ 1 | \"a\" | true ]\n"
                                                                   "{\"r\": [1, \"a\", true]}")
    , ("+ joins any two arrays",                    compilesToJSON "let g : Document =\n  r = [ 1 | \"a\" ] + [ 2 | 3 ]\n  s = [ 1 | 2 ] + [ \"a\" ]\n"
                                                                   "{\"r\": [1, \"a\", 2, 3], \"s\": [1, 2, \"a\"]}")
    , ("+ joins empty arrays",                      compilesToJSON "let g : Document =\n  r = [ ] + [ 1 ]\n  s = [ ] + [ ]\n  t = [ ] + [ 1 ]\n"
                                                                   "{\"r\": [1], \"s\": [], \"t\": [1]}")
    , ("insert takes any value into an array",      compilesToJSON "let g : Document =\n  r = insert [ 1 | 2 ] 0 \"x\"\n  s = insert [ ] 0 1\n"
                                                                   "{\"r\": [\"x\", 1, 2], \"s\": [1]}")
    , ("insert's index is an integer",              importsFailAt "TYP0002" ("inline-test", 2, 24) ["expectedRefinement = \"Integer\"", "1.5"] []
                                                                   "let g : Document =\n  r = insert [ 1 | 2 ] 1.5 \"x\"\n")
    , ("and so is replace-at's",                    failsWith "expectedRefinement = \"Integer\""
                                                                   "let g : Document =\n  r = replace_at [ 1 | 2 ] 0.5 \"x\"\n")
    , ("a whole number written with a point is one", compilesToJSON "let g : Document =\n  r = insert [ 1 | 2 ] 1 \"x\"\n"
                                                                   "{\"r\": [1, \"x\", 2]}")
    , ("an attribute pair cannot be inserted into an array", Lisp.failsWith "a datatype for insertion matching"
                                                              "(document g (:r (insert (1 2) 0 :k 1)))")
    , ("a mixed array is described as mixed",       failsWith "an Array of mixed values"
                                                              "let g : Document =\n  r = 1 + [ 1 | \"a\" ]\n")

      -- Equality
    , ("eq across types is false",                  compilesToJSON "let g : Document =\n  r = 1 == \"1\"\n  s = true == 1\n"
                                                                   "{\"r\": false, \"s\": false}")
    , ("a URI is equal to its string",              compilesToJSON "let g : Document =\n  r = (\"https://a.org\" :: Uri) == \"https://a.org\"\n"
                                                                   "{\"r\": true}")
    , ("a case literal of another type never matches", compilesToJSON "let g : Document =\n  r = 5\n        | \"5\" = \"string\"\n        | otherwise = \"number\"\n"
                                                                   "{\"r\": \"number\"}")
    , ("records are eq only with their maplets in order", compilesToJSON "let g : Document =\n  r = (a = 1; b = 2) == (b = 2; a = 1)\n"
                                                                   "{\"r\": false}")
    , ("and with them in order, they are",              compilesToJSON "let g : Document =\n  r = (a = 1; b = 2) == (a = 1; b = 2)\n"
                                                                   "{\"r\": true}")
    , ("distinct keeps records whose maplets differ only in order", compilesToJSON "let g : Document =\n  r = len (distinct [ (a = 1; b = 2) | (b = 2; a = 1) ])\n"
                                                                   "{\"r\": 2}")

      -- Ordering and arithmetic
    , ("dates cannot be ordered: they are strings", Lisp.failsWith "role = ArgumentOf (Primitive \"gt\") 1"
                                                              ("(document g (:r (gt " <> date <> " " <> date <> ")))"))
    , ("nor subtracted",                            Lisp.failsWith "- takes two numbers."
                                                              ("(document g (:r (- " <> date <> " " <> date <> ")))"))
    , ("strings cannot be ordered",                 failsWith "role = ArgumentOf (Primitive \"lt\") 1"
                                                              "let g : Document =\n  r = \"a\" < \"b\"\n")
    , ("a URI joins as a string does",              compilesToJSON "let g : Document =\n  r = (\"https://a.org/\" :: Uri) + \"x\"\n"
                                                                   "{\"r\": \"https://a.org/x\"}")
    , ("durations join as strings, as + joins",     compilesToJSON "let g : Document =\n  r = days 1 + days 2\n"
                                                                   "{\"r\": \"P1DP2D\"}")

      -- Assertions check, and only #uri and #date convert a String
    , ("#number does not convert a string",         failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                              "let g : Document =\n  r = \"5\" :: Number\n")
    , ("#uri does not accept a date",               Lisp.failsWith "expectedRefinement = \"Uri\", actualRefinement = \"a text"
                                                              ("(document g (:r #uri " <> date <> "))"))

      -- A failed property names both properties, and says why when the value's own is not enough
    , ("a URI needs a scheme",                      failsWith "actualRefinement = \"a text without a URI scheme\""
                                                              "let g : Document =\n  r = \"nope\" :: Uri\n")
    , ("a date needs ISO-8601 form",                failsWith "actualRefinement = \"a text that is not a date\""
                                                              "let g : Document =\n  r = \"1642\" :: Date\n")

      -- text is the kind, and string its old name; line, the texts with no line break, holds
      -- uri, date and duration
    , ("a text is text",                            compilesToJSON "let g : Document =\n  a = \"Spring\" :: Text\n  b = \"\" ∈ Text\n  c = 1 ∈ Text\n"
                                                                   "{\"a\": \"Spring\", \"b\": true, \"c\": false}")
    , ("string is text",                            compilesToJSON "let g : Document =\n  a = \"Spring\" :: Text\n  b = 1 ∈ Text\n"
                                                                   "{\"a\": \"Spring\", \"b\": false}")
    , ("warned of, by text's name",                 Lisp.warnsWith "'string' is now written 'text'" "(document g (:a <\"Spring\" ⊢ string>))")
    , ("and named text in its errors",              failsWith "expectedRefinement = \"Text\"" "let g : Document =\n  a = 1 :: Text\n")
    , ("a line has no line break",                  compilesToJSON "let g : Document =\n  a = \"Spring\" :: Line\n  b = \"\" ∈ Line\n  c = \"a\\nb\" ∈ Line\n"
                                                                   "{\"a\": \"Spring\", \"b\": true, \"c\": false}")
    , ("none of Unicode's",                         compilesToJSON "let g : Document =\n  a = \"a\\rb\" ∈ Line\n  b = \"a\\u{2028}b\" ∈ Line\n  c = \"a\\u{85}b\" ∈ Line\n  d = \"a\\tb\" ∈ Line\n"
                                                                   "{\"a\": false, \"b\": false, \"c\": false, \"d\": true}")
    , ("a text with one is refused",                failsWith "actualRefinement = \"a text with a line break\"" "let g : Document =\n  a = \"a\\nb\" :: Line\n")
    , ("a number is no line",                       failsWith "expectedRefinement = \"Line\", actualRefinement = \"Number\"" "let g : Document =\n  a = 1 :: Line\n")
    , ("a uri, a date and a duration are lines",    Lisp.compilesToJSON ("(document g (:a <\"https://a.org/x\" ∈ line> :b <" <> date <> " ∈ line> :c <\"P19D\" ∈ line>))")
                                                                   "{\"a\": true, \"b\": true, \"c\": true}")

      -- A URI is written as it was written: every slash of its path is kept
    , ("#uri keeps a trailing slash",               compilesToJSON "let g : Document =\n  u = \"https://a.org/x/\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org/x/\"}")
    , ("and an empty root path",                    compilesToJSON "let g : Document =\n  u = \"https://a.org/\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org/\"}")
    , ("and an empty path segment",                 compilesToJSON "let g : Document =\n  u = \"https://a.org/x//y\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org/x//y\"}")
    , ("and a leading one",                         compilesToJSON "let g : Document =\n  u = \"https://a.org//x\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org//x\"}")
    , ("and so does a remote context",              compilesToJSON "let g : Document =\n  @context = \"https://a.org/\" :: Uri\n  a        = 1\n"
                                                                   "{\"@context\": \"https://a.org/\", \"a\": 1}")
    , ("a string keeps a doubled slash",            compilesToJSON "let g : Document =\n  u = \"https://a.org/x//y\"\n"
                                                                   "{\"u\": \"https://a.org/x//y\"}")
    ]

    where
    date = "#date \"2020-01-01T00:00:00Z\""


-- Operators take two operands, as every built-in takes a fixed number of arguments: nothing
-- is unrolled, and many values are an Array, folded. A case guard compares the case's
-- target with its one operand. A count that is wrong as written is an arity error.
operators :: Group
operators = Group "Operators: operands and desugaring"
    [ ("nested + under a built-in property",        compilesToJSON "let g : Document =\n  u = \"https://a.org/\" + (\"b/\" + \"c\") :: Uri\n"
                                                                   "{\"u\": \"https://a.org/b/c\"}")
    , ("thru under a built-in property",            compilesToJSON "let g : Document =\n  d = (\"2020-01-01T00:00:00Z\" :: Date) + thru (days 1) :: Date\n"
                                                                   "{\"d\": \"2020-01-02T23:59:59Z\"}")
    , ("thru shifts back with -",                   compilesToJSON "let g : Document =\n  d = (\"2020-01-03T00:00:00Z\" :: Date) - thru (days 1)\n"
                                                                   "{\"d\": \"2020-01-02T00:00:00Z\"}")
    , ("all and fold under a property",             compilesToJSON "let g : Document =\n  r = all [ 1 < 2 | 2 < 3 ] :: Boolean\n  s = fold [ 2 | 3 | 4 ] 1 ( * ) :: Number\n"
                                                                   "{\"r\": true, \"s\": 24}")
    , ("a typed function body",                     compilesToJSON "let f = \"https://a.org/\" + (\"b/\" + \"c\") :: Uri\nlet g : Document =\n  r = f\n"
                                                                   "{\"r\": \"https://a.org/b/c\"}")
    , ("a guard compares the target",               compilesToJSON "let size n =\n  n\n    | Gt 100 = \"large\"\n    | Lt 10 = \"small\"\n    | otherwise = \"medium\"\nlet g : Document =\n  a = size 150\n  b = size 5\n  c = size 50\n"
                                                                   "{\"a\": \"large\", \"b\": \"small\", \"c\": \"medium\"}")
    , ("a guard takes one operand",                 failsWith "IncorrectArity {nameOfFunc = \"lt\", expectNoArgs = 2, actualNoArgs = 3}"
                                                              "let g : Document =\n  r = 5\n        | Lt 10 20 = \"a\"\n        | otherwise = \"b\"\n")
    , ("two bounds are a when over all",            Lisp.compilesToJSON "(document g (:r (case 5 ((when (all ((gt 5 1) (lt 5 10)))) \"a\") (otherwise \"b\")) :s (case 15 ((when (all ((gt 15 1) (lt 15 10)))) \"a\") (otherwise \"b\"))))"
                                                                   "{\"r\": \"a\", \"s\": \"b\"}")
    , ("a guard's operand is desugared",            Lisp.compilesToJSON "(document g (:r (case 5 ((lt (fold (1 2 3) 0 +)) \"a\") (otherwise \"b\"))))"
                                                                   "{\"r\": \"a\"}")
    , ("an operator needs two operands",            failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = (+) 1\n")
    , ("a comparison needs two operands",           failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = lt 1\n")
    , ("neq compares exactly two values",           failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = neq 1 2 3\n")
    , ("so a neq guard takes one operand",          failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = 5\n        | Neq 1 2 = \"a\"\n        | otherwise = \"b\"\n")
      -- ⊢ asserts and ∈ asks, of a value and a refinement written by its name, never evaluated
    , ("⊢ asserts: the value passes on",            compilesToJSON "let g : Document =\n  r = 1 :: Number\n  s = \"https://a.org/x\" :: Uri\n"
                                                                   "{\"r\": 1, \"s\": \"https://a.org/x\"}")
    , ("its ASCII spelling is |-",                  compilesToJSON "let g : Document =\n  r = 1 :: Number\n"
                                                                   "{\"r\": 1}")
    , ("|- infix, and in a signature",              compilesToJSON "let twice (x : Number) : Number = x + x\nlet g : Document =\n  a = 1 :: Number\n  b = twice 2\n"
                                                                   "{\"a\": 1, \"b\": 4}")
    , ("a value without it is a type error",        failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                              "let g : Document =\n  r = \"a\" :: Number\n")
    , ("∈ asks",                                    compilesToJSON "let g : Document =\n  r = 1 ∈ Number\n  s = \"a\" ∈ Number\n"
                                                                   "{\"r\": true, \"s\": false}")
    , ("a refinement of the module",                Lisp.compilesToJSON (titledLisp <> "(document g (:r <(:_label \"A\") ⊢ titled> :s <(:x 1) ∈ titled>))")
                                                                   "{\"r\": {\"_label\": \"A\"}, \"s\": false}")
    , ("which a value without it fails",            Lisp.failsWith "expectedRefinement = \"Titled\""
                                                              (titledLisp <> "(document g (:r <(:x 1) ⊢ titled>))"))
    , ("∈ heads a case branch",                     Lisp.compilesToJSON "(document g (:r (case 1 ((∈ text) \"text\") (otherwise \"other\"))))"
                                                                   "{\"r\": \"other\"}")
    , ("a hole makes ∈ a function",                 Lisp.compilesToJSON "(document g (:r (filter (1 \"a\") <? ∈ text>)))"
                                                                   "{\"r\": [\"a\"]}")
    , ("⊢ chains, asserting each",                  Lisp.compilesToJSON (titledLisp <> "(document g (:r <(:_label \"A\") ⊢ record ⊢ titled>))")
                                                                   "{\"r\": {\"_label\": \"A\"}}")
    , ("the refinement is a name, not a value",     compilesToJSON "let g : Document =\n  r = \"a\" :: Text\n  where text = 1\n"
                                                                   "{\"r\": \"a\"}")
    , ("a binding of satisfies does not capture ∈", compilesToJSON "let g : Document =\n  r = 1 ∈ Number\n  where satisfies = fn a b => \"mine\"\n"
                                                                   "{\"r\": true}")
    , ("one that is not a name is an error",        Lisp.failsWith " value refinement), or <value"
                                                              "(document g (:r (⊢ 1 (array))))")
    , ("as is ∈ of one operand outside a case",     Lisp.failsWith "as the head of a case branch"
                                                              "(document g (:r (∈ 1)))")
    , ("no function is named in",                   Lisp.failsWith "'in' is read by its syntax"
                                                              "(define/procedure in (a b) a) (document g (:r 1))")

      -- ∪ ∩ ∖ of types, prefix or infix, wherever a type is written; the value never changes
    , ("⊢ a union, through either side",            compilesToJSON "let g : Document =\n  a = 1 :: Text ∪ Number\n  b = \"x\" :: Text ∪ Number\n"
                                                                   "{\"a\": 1, \"b\": \"x\"}")
    , ("outside both is a type error",              failsWith "expectedRefinement = \"Text \\8746 Number\""
                                                              "let g : Document =\n  r = true :: Text ∪ Number\n")
    , ("an intersection holds both",                compilesToJSON "let g : Document =\n  r = \"https://a.org\" :: Text ∩ Uri\n"
                                                                   "{\"r\": \"https://a.org\"}")
    , ("and refuses a value in one only",           failsWith "RefinementFailed"
                                                              "let g : Document =\n  r = \"x\" :: Text ∩ Uri\n")
    , ("a difference refuses what it takes away",   compilesToJSON "let g : Document =\n  a = \"x\" ∈ Text ∖ Uri\n  b = \"https://a.org\" ∈ Text ∖ Uri\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("a chain, and nesting",                      compilesToJSON "let g : Document =\n  a = 1 ∈ Text ∪ Number ∪ Boolean\n  b = 1 ∈ (Text ∪ Number) ∩ Number\n"
                                                                   "{\"a\": true, \"b\": true}")
    , ("in a binder and a return type",             compilesToJSON "let f (x : Text ∪ Number) : Text ∪ Number = x\nlet g : Document =\n  r = f 1\n"
                                                                   "{\"r\": 1}")
    , ("as a case head",                            Lisp.compilesToJSON "(document g (:r (case 1 ((∈ (∪ uri date)) \"when\") (otherwise \"other\"))))"
                                                                   "{\"r\": \"other\"}")
    , ("a union takes two types or more",           compilesToJSON "let f (x : Text ∪ Number ∪ Boolean) = x\nlet g : Document =\n  a = f true\n  b = \"x\" ∈ \"EUR\" ∪ \"GBP\" ∪ \"FRF\"\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("and so does an intersection",               compilesToJSON "let g : Document =\n  a = 3 ∈ Number ∩ Gt 1 ∩ Lt 5\n  b = 7 ∈ Number ∩ Gt 1 ∩ Lt 5\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("infix alike, one operator repeated",        compilesToJSON "let g : Document =\n  a = \"GBP\" ∈ \"EUR\" ∪ \"GBP\" ∪ \"FRF\"\n"
                                                                   "{\"a\": true}")
    , ("a chain is written as one set",             failsWith "expectedRefinement = \"\\\"EUR\\\" \\8746 \\\"GBP\\\" \\8746 \\\"FRF\\\"\""
                                                              "let f (c : \"EUR\" ∪ \"GBP\" ∪ \"FRF\") = c\nlet g : Document =\n  a = f \"USD\"\n")
    , ("a union of one is refused",                 Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<x ⊢ (∪ text)>) x) (document g (:r 1))")
    , ("its hint writes types as they are written", Lisp.failsWith "<r \\8866 (record <label \\8614 text>)>"
                                                              "(define/procedure f (<x ⊢ (∪ text)>) x) (document g (:r 1))")
    , ("as does an assertion's",                    Lisp.failsWith "Perhaps write <x \\8866 text>, or"
                                                              "(document g (:r <1 ⊢ (∪ 1)>))")
    , ("a difference takes two",                    Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<x ⊢ (∖ value text number)>) x) (document g (:r 1))")
    , ("and does not chain",                        Lisp.failsWith "'setminus' does not chain."
                                                              "(document g (:a <1 ∈ <value ∖ text ∖ number>>))")
    , ("each of them a type",                       Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<x ⊢ (∪ text (make array))>) x) (document g (:r 1))")
    , ("an unknown refinement inside is reported",  failsWith "Unknown refinement: Titeld"
                                                              "let g : Document =\n  r = 1 :: Number ∪ Titeld\n")
    , ("an error inside a side stays that error",   Lisp.failsWith "expectedRefinement = \"Text\""
                                                              (titledLisp <> "(define/refinement broken (<x ⊢ number>) (eq <x ⊢ text> \"s\")) (document g (:r <1 ⊢ (∪ broken number)>))"))

      -- (array p): an array whose every element is in p
    , ("every element in p",                        compilesToJSON "let g : Document =\n  a = [ 1 | 2 | 3 ] :: Array Number\n  b = [ ] :: Array Text\n"
                                                                   "{\"a\": [1, 2, 3], \"b\": []}")
    , ("a value that is no array is refused",       failsWith "expectedRefinement = \"Array Number\""
                                                              "let g : Document =\n  r = \"x\" :: Array Number\n")
    , ("an element outside is named",               failsWith "an array whose element 3 is Text"
                                                              "let g : Document =\n  r = [ 1 | 2 | \"x\" ] :: Array Number\n")
    , ("nested, and over a union",                  compilesToJSON "let g : Document =\n  a = [ [ 1 ] | [ 2 | 3 ] ] :: Array (Array Number)\n  b = [ 1 | \"a\" ] ∈ Array (Text ∪ Number)\n"
                                                                   "{\"a\": [[1], [2, 3]], \"b\": true}")
    , ("in a binder",                               compilesToJSON "let total (xs : Array Number) : Number = fold xs 0 (+)\nlet g : Document =\n  r = total [ 1 | 2 | 3 ]\n"
                                                                   "{\"r\": 6}")
    , ("as a case head",                            Lisp.compilesToJSON "(document g (:r (case (1 2) ((∈ (array text)) \"words\") (otherwise \"other\"))))"
                                                                   "{\"r\": \"other\"}")
    , ("(array) is no type",                        Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<x ⊢ (array)>) x) (document g (:r 1))")
    , ("nor is (array a b)",                        Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<x ⊢ (array text number)>) x) (document g (:r 1))")
    , ("an error inside an element's check stays",  Lisp.failsWith "expectedRefinement = \"Text\""
                                                              (titledLisp <> "(define/refinement broken (<x ⊢ number>) (eq <x ⊢ text> \"s\")) (document g (:r <(1) ⊢ (array broken)>))"))
    , ("a refinement over its own parts descends",  Lisp.compilesToJSON "(define/refinement tree (<n ⊢ record>) (doc \"Its parts are trees.\") <(get-or n () part) ∈ (array tree)>) (document g (:r <(:part ((:part ()))) ∈ tree>))"
                                                                   "{\"r\": true}")

      -- (record :k p …): a record with at least these keys, each value in its type
    , ("a record with the keys",                    compilesToJSON "let g : Document =\n  r = (label = \"a\"; part = [ ]) :: Record label -> Text; part -> Array ..\n"
                                                                   "{\"r\": {\"label\": \"a\", \"part\": []}}")
    , ("other keys are left alone",                 compilesToJSON "let g : Document =\n  r = (label = \"a\"; note = 1) :: Record label -> Text ..\n"
                                                                   "{\"r\": {\"label\": \"a\", \"note\": 1}}")
    , ("a value that is no record is refused",      failsWith "expectedRefinement = \"Record label -> Text ..\""
                                                              "let g : Document =\n  r = \"x\" :: Record label -> Text ..\n")
    , ("a missing key is named",                    failsWith "a record without label"
                                                              "let g : Document =\n  r = (note = 1) :: Record label -> Text ..\n")
    , ("a value outside its key's type is named",   failsWith "a record whose label is Number"
                                                              "let g : Document =\n  r = (label = 1) :: Record label -> Text ..\n")
    , ("the keys are asked in the order written",   failsWith "a record without label"
                                                              "let g : Document =\n  r = (part = 1) :: Record label -> Text; part -> Array ..\n")
    , ("(record) is every record",                  compilesToJSON "let g : Document =\n  a = (empty :: Record) :: Record\n  b = (k = 1) ∈ Record\n  c = 1 ∈ Record\n"
                                                                   "{\"a\": {}, \"b\": true, \"c\": false}")

      -- Maplet types, <k ↦ p>: a record type is built from them, and alone one asks the value at
      -- its key, or the element at its position; |-> spells ↦, and both read as at
    , ("a record type of maplet types",             compilesToJSON "let g : Document =\n  r = (label = \"a\"; part = [ ]) :: Record label -> Text; part -> Array ..\n"
                                                                   "{\"r\": {\"label\": \"a\", \"part\": []}}")
    , ("and so is written in messages",             failsWith "expectedRefinement = \"Record label -> Text ..\""
                                                              "let g : Document =\n  r = (label = 1) :: Record label -> Text ..\n")
    , ("alone, the value at a key",                 compilesToJSON "let g : Document =\n  a = (x = 1) ∈ Record x -> Number\n  b = (x = 1) ∈ Record x -> Text\n  c = (y = 1) ∈ Record x -> Number\n  d = 1 ∈ Record x -> Number\n"
                                                                   "{\"a\": true, \"b\": false, \"c\": false, \"d\": false}")
    , ("or the element at a position, from 0",      Lisp.compilesToJSON "(document g (:a <(make array 1 \"a\") ∈ <1 ↦ text>> :b <(make array 1 \"a\") ∈ <0 ↦ text>> :c <(make array 1) ∈ <3 ↦ text>>))"
                                                                   "{\"a\": true, \"b\": false, \"c\": false}")
    , ("beyond the end, the array's length is named", Lisp.failsWith "given = \"an array of 1 elements\""
                                                              "(document g (:r <(make array 1) ⊢ <3 ↦ text>>))")
    , ("↦ is at",                                   compilesToJSON "let g : Document =\n  r = (x = 1) ∈ Record x -> Number\n"
                                                                   "{\"r\": true}")
    , ("(has k) is the records with the key",       compilesToJSON "let g : Document =\n  a = (x = 1) ∈ Has x\n  b = (y = 1) ∈ Has x\n  c = (x = 1) ∈ Has x\n"
                                                                   "{\"a\": true, \"b\": false, \"c\": true}")

      -- A text, a number or a boolean written in a type is that one value, its singleton
    , ("a value in a type is its singleton",        compilesToJSON "let g : Document =\n  a = 3 ∈ 3\n  b = 3 ∈ 4\n  c = true ∈ false\n  d = \"é\" ∈ \"é\"\n  e = \"3\" ∈ 3\n"
                                                                   "{\"a\": true, \"b\": false, \"c\": false, \"d\": true, \"e\": false}")
    , ("so a maplet type can fix a key's value",    compilesToJSON "let g : Document =\n  a = (type = \"Person\"; _label = \"M\") ∈ Record type -> \"Person\" ..\n  b = (type = \"Group\") ∈ Record type -> \"Person\" ..\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("and a union of them is told apart by the data", compilesToJSON "let g : Document =\n  r = (type = \"Group\") ∈ Record type -> \"Person\" .. ∪ Record type -> \"Group\" ..\n"
                                                                   "{\"r\": true}")
    , ("a singleton is written as the value",       failsWith "expectedRefinement = \"Record type -> \\\"Person\\\" ..\""
                                                              "let g : Document =\n  r = (type = \"Group\") :: Record type -> \"Person\" ..\n")

      -- Binders, ?x: a part named where the refinement holds, in a parameter's type or a case
      -- branch's, bound around the body; the subject keeps its own name
    , ("a parameter's type names the parts it reads", compilesToJSON "let span (r : Record begin -> ?b; end -> ?e ..) = [ b | e ]\nlet g : Document =\n  r = span (begin = \"a\"; end = \"b\")\n"
                                                                   "{\"r\": [\"a\", \"b\"]}")
    , ("a binder can hold a type",                  compilesToJSON "let label_of (r : Record _label -> (?l : Line)) = l\nlet g : Document =\n  r = label_of (_label = \"Manet\")\n"
                                                                   "{\"r\": \"Manet\"}")
    , ("a part outside it is the caller's",         failsWith "role = ArgumentOf (Defined \"label-of\") 1"
                                                              "let label_of (r : Record _label -> ?l) = l\nlet g : Document =\n  r = label_of (name = \"Manet\")\n")
    , ("a case branch names what it asks",          Lisp.compilesToJSON "(define/procedure describe (r) (case r ((∈ (record <type ↦ \"Person\"> <_label ↦ ?l>)) (++ \"a person: \" l)) ((∈ <_label ↦ ?l>) l) (otherwise \"nothing\"))) (document g (:a (describe (:type \"Person\" :_label \"M\")) :b (describe (:type \"Group\" :_label \"X\")) :c (describe 3)))"
                                                                   "{\"a\": \"a person: M\", \"b\": \"X\", \"c\": \"nothing\"}")
    , ("binders nest, and name positions",          Lisp.compilesToJSON "(define/procedure first-name (xs) (case xs ((∈ <0 ↦ <name ↦ ?n>>) n) (otherwise \"none\"))) (document g (:a (first-name (make array (:name \"Spring\"))) :b (first-name (make array 1))))"
                                                                   "{\"a\": \"Spring\", \"b\": \"none\"}")
    , ("a binder's name is bound once",             Lisp.failsWith "The parameter 'r' is bound more than once."
                                                              "(define/procedure f (<r ⊢ <a ↦ ?r>>) r) (document g (:r 1))")
    , ("a binder under ∪ names no one value",       Lisp.failsWith "The binder ?x names no one value."
                                                              "(define/procedure f (<r ⊢ (∪ <a ↦ ?x> <b ↦ ?y>)>) x) (document g (:r 1))")
    , ("as under (array p)",                        Lisp.failsWith "The binder ?x names no one value."
                                                              "(define/procedure f (<r ⊢ (array <a ↦ ?x>)>) r) (document g (:r 1))")
    , ("a branch's binders are its own",            Lisp.failsWith "variableName = \"y\""
                                                              "(define/procedure f (r) (case r ((∈ <a ↦ ?x>) y) (otherwise 1))) (document g (:r (f (:a 1))))")
    , ("recursion through a binder descends",       Lisp.compilesToJSON "(define/procedure depth ⊢ number (n) (case n ((∈ <part ↦ ?p>) (+ 1 (depth p))) (otherwise 0))) (document g (:r (depth (:part (:part (:x 1))))))"
                                                                   "{\"r\": 2}")
    , ("a hole ends where infix closes",            compilesToJSON "let f (r : Record a -> ?x) = x\nlet g : Document =\n  r = f (a = 1)\n"
                                                                   "{\"r\": 1}")
    , ("nested, and in a union",                    compilesToJSON "let g : Document =\n  a = (t = (b = \"x\")) ∈ Record t -> (Record b -> Text ..) ..\n  b = (n = 1) ∈ Record s -> Text .. ∪ Record n -> Number ..\n"
                                                                   "{\"a\": true, \"b\": true}")
    , ("in a binder",                               compilesToJSON "let label_of (r : Record label -> Text ..) : Text = get r label\nlet g : Document =\n  r = label_of (label = \"a\")\n"
                                                                   "{\"r\": \"a\"}")
    , ("as a case head",                            Lisp.compilesToJSON "(document g (:r (case (:part ()) ((∈ (record :part array)) \"node\") (otherwise \"leaf\"))))"
                                                                   "{\"r\": \"node\"}")
    , ("an error inside a key's check stays",       Lisp.failsWith "expectedRefinement = \"Text\""
                                                              (titledLisp <> "(define/refinement broken (<x ⊢ number>) (eq <x ⊢ text> \"s\")) (document g (:r <(:k 1) ⊢ (record :k broken)>))"))
    , ("a refinement through its own keys descends", compilesToJSON "refinement Tree =\n  doc \"A leaf, or parts that are trees.\"\n  <n ∈ Record : n ∈ Record leaf -> Text .. ∪ Record part -> (Array Tree) ..>\nlet g : Document =\n  r = (part = [ (leaf = \"a\") ]) ∈ Tree\n"
                                                                   "{\"r\": true}")
    , ("a record type is read",                     compilesToJSON "let f (r : Record label -> Text; part -> (Array Record) ..) = r\nlet g : Document =\n  ok = 1\n"
                                                                   "{\"ok\": 1}")
    , ("(record) is read too",                      compilesToJSON "let f (r : Record) = r\nlet g : Document =\n  ok = 1\n"
                                                                   "{\"ok\": 1}")
    , ("a key written twice is no type",            Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<r ⊢ (record :k text :k number)>) r) (document g (:ok 1))")
    , ("reported at the second pair",               Lisp.failsWith "line 1, col 43"
                                                              "(define/procedure f (<r ⊢ (record :k text :k number)>) r) (document g (:ok 1))")
    , ("a key's type is a type",                    Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<r ⊢ (record :k (make array))>) r) (document g (:ok 1))")
    , ("and every item is a pair",                  Lisp.failsWith "A type is a refinement's name"
                                                              "(define/procedure f (<r ⊢ (record :k text number)>) r) (document g (:ok 1))")

      -- (record) is every record, so it is a warning (WRN0008) that suggests record
    , ("(record) in a binder warns",                Lisp.warnsWith "(record) is the type record"
                                                              "(define/procedure f (<r ⊢ (record)>) r) (document g (:ok 1))")
    , ("and as a return type",                      Lisp.warnsWith "(record) is the type record"
                                                              "(define/procedure f ⊢ (record) () (make record)) (document g (:ok 1))")
    , ("and in an assertion",                       Lisp.warnsWith "(record) is the type record"
                                                              "(document g (:r <(make record) ⊢ (record)>))")
    , ("and in a fn's binder",                      Lisp.warnsWith "(record) is the type record"
                                                              "(document g (:r (map ((:k 1)) (fn (<r ⊢ (record)>) r))))")
    , ("and nested in a type",                      Lisp.warnsWith "(record) is the type record"
                                                              "(define/procedure f (<xs ⊢ (array (record))>) xs) (document g (:ok 1))")
    , ("a record type with keys does not",          compilesWithoutWarnings "let f (r : Record k -> Text ..) = r\nlet g : Document =\n  ok = 1\n")

      -- prose: bar lines, a bar and a space or a bar alone at its line's end beginning each line of
      -- raw text, folded into one string where it is written
    , ("prose folds its lines into a string",       compilesToJSON "let g : Document =\n  r = \"a b\"\n"
                                                                   "{\"r\": \"a b\"}")
    , ("a bar alone begins a paragraph",            compilesToJSON "let g : Document =\n  r = \"a b\\n\\nc\"\n"
                                                                   "{\"r\": \"a b\\n\\nc\"}")
    , ("each bare bar is a break, at the ends too",  compilesToJSON "let g : Document =\n  r = \"\\n\\na\\n\\n\\n\\nb\\n\\n\"\n"
                                                                   "{\"r\": \"\\n\\na\\n\\n\\n\\nb\\n\\n\"}")
    , ("each line is trimmed",                      compilesToJSON "let g : Document =\n  r = \"x y\"\n"
                                                                   "{\"r\": \"x y\"}")
    , ("a bar line is raw text",                    compilesToJSON "let g : Document =\n  r = \"a ; \\\"b\\\" (c \\\\d\"\n"
                                                                   "{\"r\": \"a ; \\\"b\\\" (c \\\\d\"}")
    , ("Windows line endings too",                  compilesToJSON "let g : Document =\n  r = \"a b\"\n"
                                                                   "{\"r\": \"a b\"}")
    , ("prose is a string where it is written, a doc too", compilesWithoutWarnings "refinement Titled =\n  doc \"Has a label.\"\n  Has _label\nlet g : Document =\n  r = 1\n")
    , ("bar lines are prose's alone",               Lisp.failsWith "Bar lines are written only in prose"
                                                              "(document g (:r | a\n ))")
    , ("and prose takes nothing else",              Lisp.failsWith "prose is written with bar lines"
                                                              "(document g (:r (prose \"a\")))")
    , ("|- still asserts",                          compilesToJSON "let g : Document =\n  r = 1 :: Number\n"
                                                                   "{\"r\": 1}")
    , ("a bar in a string is text",                 compilesToJSON "let g : Document =\n  r = \"| a\"\n"
                                                                   "{\"r\": \"| a\"}")
    , ("a bar in a comment is a comment",           compilesToJSON "let g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("and in a block comment",                    compilesToJSON "let g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("a bar against text begins no bar line",     failsWith "|x"
                                                              "let g : Document =\n  r = |x\n")

      -- graph, the old name of document, still works, with a warning (WRN0001) that names document
    , ("graph still writes a document",            Lisp.compilesToJSON "(graph g (:r 1))"
                                                                   "{\"r\": 1}")
    , ("with a warning that names document",        Lisp.warnsWith "'graph' is now written 'document'"
                                                              "(graph g (:r 1))")
    , ("document does not warn",                    compilesWithoutWarnings "let g : Document =\n  r = 1\n")

      -- The old hash-marked spellings still work until 0.8.0.0, each with a warning (WRN0001)
      -- that names what replaces it where it is written
    , ("an old assertion warns",                    Lisp.warnsWith "'#string' is now written '<x ⊢ string>'"
                                                              "(document g (:r #string \"a\"))")
    , ("and still asserts",                         compilesToJSON "let g : Document =\n  r = \"a\" :: Text\n"
                                                                   "{\"r\": \"a\"}")
    , ("an old parameter type warns",               Lisp.warnsWith "'#number' is now written '<x ⊢ number>'"
                                                              "(define/procedure f (#number n) n) (document g (:r (f 1)))")
    , ("an old return type is now ⊢ p",             Lisp.warnsWith "'#record' is now written '⊢ record'"
                                                              "(define/procedure f #record () (:a 1)) (document g (:r (f)))")
    , ("and a constant's",                          Lisp.warnsWith "'#array' is now written '⊢ array'"
                                                              "(define/constant c #array (1 2)) (document g (:r c))")
    , ("and a fn's",                                Lisp.warnsWith "'#number' is now written '⊢ number'"
                                                              "(document g (:r (let ($f (fn #number (n) n)) (f 1))))")
    , ("an old question is now ∈",                  Lisp.warnsWith "'(satisfies x #number)' is now written '<x ∈ number>'"
                                                              "(document g (:r (satisfies 1 #number)))")
    , ("and an old case head (∈ p)",                Lisp.warnsWith "'(satisfies #number)' is now written '(∈ number)'"
                                                              "(document g (:r (case 1 ((satisfies #number) \"n\") (otherwise \"o\"))))")
    , ("the old empty record is now (make record)", Lisp.warnsWith "'#record-empty' is now written '(make record)'"
                                                              "(document g (:r #record-empty))")
    , ("and the old empty array (make array)",      Lisp.warnsWith "'#array-empty' is now written '(make array)'"
                                                              "(document g (:r #array-empty))")
    , ("the current spellings do not warn",         compilesWithoutWarnings "let f (n : Number) : Record =\n  n = n\nlet g : Document =\n  r = f 1\n  q = 1 ∈ Number\n  e = empty :: Record\n")

      -- Ouro has no triple-quoted strings: """Spring""" is three strings, which a warning (WRN0009) points to prose
    , ("\"\"\"text\"\"\" warns",                     Lisp.warnsWith "Ouro has no triple-quoted strings"
                                                              "(document g (:r (\"\"\"Spring\"\"\")))")
    , ("and is three strings",                      compilesToJSON "let g : Document =\n  r = [ \"\" | \"Spring\" | \"\" ]\n"
                                                                   "{\"r\": [\"\", \"Spring\", \"\"]}")
    , ("two strings written apart do not warn",     compilesWithoutWarnings "let g : Document =\n  r = [ \"\" | \"x\" ]\n")
    , ("nor does an empty string",                  compilesWithoutWarnings "let g : Document =\n  r = \"\"\n")

      -- '<' and '>' delimit an infix expression, its '<' written against the first operand and
      -- its '>' against the last; written apart, they are lt and gt. ≤ ≥ ≠ are leq geq neq
    , ("< apart is lt",                             Lisp.compilesToJSON "(document g (:a (< 1 2) :b <2 < 1> :c (map (make array 1 3) (< ? 2))))"
                                                                    "{\"a\": true, \"b\": false, \"c\": [true, false]}")
    , ("> apart is gt",                             compilesToJSON "let g : Document =\n  a = 1 > 2\n  b = 2 > 1\n"
                                                                    "{\"a\": false, \"b\": true}")
    , ("as a relation in a type",                   compilesToJSON "let g : Document =\n  a = 1700 :: Gt 1600\n  b = 5 ∈ Lt 3\n  c = 5\n        | Gt 3 = \"big\"\n        | otherwise = \"small\"\n"
                                                                    "{\"a\": 1700, \"b\": false, \"c\": \"big\"}")
    , ("infix inside infix is unchanged",           compilesToJSON "let g : Document =\n  r = 1 < 2 and 3 > 2\n"
                                                                    "{\"r\": true}")
    , ("≤ ≥ ≠ are leq geq neq",                     compilesToJSON "let g : Document =\n  a = 2 <= 2\n  b = 3 >= 4\n  c = 1 != 2\n  d = 5 :: Geq 1 ∩ Leq 9\n"
                                                                    "{\"a\": true, \"b\": false, \"c\": true, \"d\": 5}")
    , ("<= is now ≤",                               Lisp.failsWith "'<=' is now '\\8804': (\\8804 a b), or (leq a b)"
                                                              "(document g (:r (<= 1 2)))")
    , (">= is now ≥",                               Lisp.failsWith "'>=' is now '\\8805': (\\8805 a b), or (geq a b)"
                                                              "(document g (:r (>= 1 2)))")
    , ("a > against its operand closes no <",       Lisp.failsWith "As gt, '>' is written apart"
                                                              "(document g (:r (1> 2)))")
    , ("= is now eq",                               Lisp.failsWith "'=' is now 'eq': (eq a b)"
                                                              "(document g (:r (= 1 2)))")
    , ("/= is now ≠",                               failsWith "'/=' is now '\\8800': (\\8800 a b), or (neq a b)"
                                                              "let g : Document =\n  r = (/=) 1 2\n")

      -- <a op b> is (op a b), as SRFI 105's {a op b}: no precedence, nesting written, and a
      -- chain only where a left fold means something
    , ("<a op b> is (op a b)",                      compilesToJSON "let g : Document =\n  r = 1 < 2\n  s = \"a\" == \"b\"\n"
                                                                   "{\"r\": true, \"s\": false}")
    , ("a chain folds left",                        compilesToJSON "let g : Document =\n  r = 1 + 2 + 3\n  s = 10 - 2 - 3\n"
                                                                   "{\"r\": 6, \"s\": 5}")
    , ("nesting is written",                        compilesToJSON "let g : Document =\n  r = 2 < 1 + 2\n  s = (10 - 2) * 3\n"
                                                                   "{\"r\": true, \"s\": 24}")
    , ("any name of two arguments is an operator",  compilesToJSON "let plus a b = a + b\nlet g : Document =\n  r = plus 1 2\n"
                                                                   "{\"r\": 3}")
    , ("a hole makes it a function",                Lisp.compilesToJSON "(document g (:r (filter (1500 1700) <? gt 1600>)))"
                                                                   "{\"r\": [1700]}")
    , ("one element is not infix",                  Lisp.failsWith "An infix expression has an operator between each two operands"
                                                              "(document g (:r <1>))")
    , ("nor are two",                               Lisp.failsWith "An infix expression has an operator between each two operands"
                                                              "(document g (:r <not true>))")
    , ("nor an operand without its operator",       Lisp.failsWith "An infix expression has an operator between each two operands"
                                                              "(document g (:r <1 + 2 3>))")
    , ("an operator is a name",                     Lisp.failsWith "An infix operator is a name"
                                                              "(document g (:r <1 (array) 2>))")
    , ("mixed operators are nested by hand",        Lisp.failsWith "'+' and '-' are mixed in one infix expression."
                                                              "(document g (:r <1 + 2 - 3>))")
    , ("a relation does not chain",                 Lisp.failsWith "Write each pair: (all (<a lt b> <b lt c>))."
                                                              "(document g (:r <1 lt 2 lt 3>))")
    , ("nor does a function of the module",         Lisp.failsWith "Nest it: <<a plus b> plus c>."
                                                              "(define/procedure plus (a b) (+ a b)) (document g (:r <1 plus 2 plus 3>))")
    , ("-> is a name of its own",                   compilesToJSON "let g : Document =\n  r = 1 |> (+) 2\n"
                                                                   "{\"r\": 3}")
    , ("with a variant after a /, not yet a form",  Lisp.failsWith "A qualified name, module/function"
                                                              "(document g (:r (->/or 1 0 (+ 2))))")
    , ("written apart from what follows it",        Lisp.failsWith "'->' is written apart from what follows it"
                                                              "(document g (:r (->x 1)))")
    , ("a bare thru is not a value",                failsWith "thru"
                                                              "let g : Document =\n  r = thru (days 1) :: Date\n")
    ]
    where
    titled = "refinement Titled =\n  <r ∈ Record : r ∈ Has _label>\n"
    titledLisp = "(define/refinement titled (<r ⊢ record>) (has r _label)) "


-- How a form is read, from its direct elements only, never their types: a call if it
-- starts with a symbol, a record if any element is a ':key value' attribute pair (or a context),
-- and an array otherwise. A record inside an array has its own parentheses.
classification :: Group
classification = Group "Classification: records, arrays and calls"
    [ ("an array holds values of any type",         compilesToJSON "let g : Document =\n  r = [ 1\n        ---\n        \"a\"\n        ---\n        true\n        ---\n        k = 1\n        ---\n        [ 2 | 3 ] ]\n"
                                                                   "{\"r\": [1, \"a\", true, {\"k\": 1}, [2, 3]]}")
    , ("inlays alone are an array, spliced",        compilesToJSON "let g : Document =\n  r =\n    include [ 1 | 2 ]\n    include [ 3 ]\n"
                                                                   "{\"r\": [1, 2, 3]}")
    , ("so a record's inlays alone need make",      failsWith "a valid Array to inlay"
                                                              "let a =\n  k = 1\nlet b =\n  j = 2\nlet g : Document =\n  include a\n  include b\n")

      -- make makes what its kind names, whatever the shape of what follows
    , ("make array begins with a name",             compilesToJSON "let k = \"x\"\nlet g : Document =\n  r = [ k | 2 ]\n"
                                                                   "{\"r\": [\"x\", 2]}")
    , ("its empty values",                          compilesToJSON "let g : Document =\n  a = [ ]\n  b = empty :: Record\n"
                                                                   "{\"a\": [], \"b\": {}}")
    , ("make record takes a literal's items",       compilesToJSON "let g : Document =\n  r =\n    k = 1\n    j = 1 + 1\n"
                                                                   "{\"r\": {\"k\": 1, \"j\": 2}}")
    , ("and its inlays alone",                      Lisp.compilesToJSON "(document g (:r (make record (inlay (:a 1)) (inlay (:b 2)))))"
                                                                   "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("the kind is a record or an array",          failsWith "make makes a record or an array"
                                                              "let g : Document =\n  r = make string \"a\"\n")
    , ("written by its name",                       Lisp.failsWith "make makes a record or an array"
                                                              "(document g (:r (make)))")
    , ("its names are checked",                     failsWith "'nope' is not bound here"
                                                              "let g : Document =\n  r = [ nope ]\n")
    , ("no function is named make",                 failsWith "'make' is read by its syntax"
                                                              "let make x = x\nlet g : Document =\n  r = 1\n")
    , ("a record in an array has its own parentheses", compilesToJSON "let g : Document =\n  r = [ k = 1\n        ---\n        \"x\"\n        ---\n        3 ]\n"
                                                                   "{\"r\": [{\"k\": 1}, \"x\", 3]}")
    , ("an array of one record",                    compilesToJSON "let g : Document =\n  r = [ a = 1 ]\n"
                                                                   "{\"r\": [{\"a\": 1}]}")
    , ("an attribute pair makes a record",          compilesToJSON "let g : Document =\n  r =\n    a = 1\n"
                                                                   "{\"r\": {\"a\": 1}}")
    , ("a loose value in a record is an error",     Lisp.failsWith "a value without a key"
                                                              "(document g (:r (:a 1 2)))")
    , ("one attribute pair among values makes a record", Lisp.failsWith "a value without a key"
                                                              "(document g (:r (1 :a 2)))")
    , ("and the message says how to keep the array", Lisp.failsWith "if an array was meant, put the attribute pair in a record of its own, (1 (:a 2))"
                                                              "(document g (:r (1 :a 2)))")
    , ("array builds an Array of computed values",  compilesToJSON "let g : Document =\n  r = [ 1 + 1 | \"a\" ]\n"
                                                                   "{\"r\": [2, \"a\"]}")
    , ("and of no values, an empty one",            compilesToJSON "let g : Document =\n  r = [ ]\n"
                                                                   "{\"r\": []}")
    , ("and without a warning",                     compilesWithoutWarnings "let g : Document =\n  r = [ 1 | 2 ]\n")
    , ("list, its old name, is an error naming it", failsWith "'list' is now 'array': (array 1 2 3)."
                                                              "let g : Document =\n  r = list 1 2\n")
    , ("inside a procedure too",                    failsWith "'list' is now 'array'"
                                                              "let f (n : Number) : Array = list n\nlet g : Document =\n  r = f 1\n")
    , ("but a module may define its own list",      compilesToJSON "let list (s : Text) : Text = s\nlet g : Document =\n  r = list \"a\"\n"
                                                                   "{\"r\": \"a\"}")
    , ("linked-art builds its arrays with array",   compilesWithoutWarnings "import linked_art/base\nimport linked_art/actor\nimport linked_art/digital\nimport linked_art/exhibition\nimport linked_art/object\nimport linked_art/provenance\nlet g : Document =\n  r = 1\n")
    ]


-- Calendar arithmetic. Months and years clip to the end of a shorter month instead of
-- rolling over into the next one, so a shift never skips past the month it lands in.
dates :: Group
dates = Group "Dates: calendar arithmetic"
    [ ("a month after 31 January is 29 February",   Lisp.compilesToJSON ("(document g (:r (+ " <> date "2020-01-31" <> " (months 1))))")
                                                                   "{\"r\": \"2020-02-29T00:00:00Z\"}")
    , ("or 28 February outside a leap year",        Lisp.compilesToJSON ("(document g (:r (+ " <> date "2021-01-31" <> " (months 1))))")
                                                                   "{\"r\": \"2021-02-28T00:00:00Z\"}")
    , ("a month after 31 May is 30 June",           Lisp.compilesToJSON ("(document g (:r (+ " <> date "2020-05-31" <> " (months 1))))")
                                                                   "{\"r\": \"2020-06-30T00:00:00Z\"}")
    , ("a month before 31 March is 29 February",    Lisp.compilesToJSON ("(document g (:r (- " <> date "2020-03-31" <> " (months 1))))")
                                                                   "{\"r\": \"2020-02-29T00:00:00Z\"}")
    , ("a year after 29 February is 28 February",   Lisp.compilesToJSON ("(document g (:r (+ " <> date "2020-02-29" <> " (years 1)) :s (+ " <> date "2020-02-29" <> " (years 4))))")
                                                                   "{\"r\": \"2021-02-28T00:00:00Z\", \"s\": \"2024-02-29T00:00:00Z\"}")
    , ("thru a month ends that month",              Lisp.compilesToJSON ("(document g (:r (+ " <> date "2020-01-31" <> " (thru (months 1))) :s (+ " <> date "2020-01-31" <> " (thru (months 0)))))")
                                                                   "{\"r\": \"2020-02-29T23:59:59Z\", \"s\": \"2020-01-31T23:59:59Z\"}")

      -- A year has at least four digits, as ISO 8601 and xsd:dateTime require
    , ("a year before 1000 keeps its leading zeros", compilesToJSON "let g : Document =\n  d = \"0079-08-24T12:00:00Z\" :: Date\n"
                                                                   "{\"d\": \"0079-08-24T12:00:00Z\"}")
    , ("as its arithmetic and to-string do",        compilesToJSON "let g : Document =\n  d = (\"0079-08-24T12:00:00Z\" :: Date) + days 2\n  s = to_string (\"0079-08-24T12:00:00Z\" :: Date)\n"
                                                                   "{\"d\": \"0079-08-26T12:00:00Z\", \"s\": \"0079-08-24T12:00:00Z\"}")
    , ("a year of fewer than four digits is not a date", failsWith "a text that is not a date"
                                                                   "let g : Document =\n  d = \"81-01-01T00:00:00Z\" :: Date\n")
    , ("nor through linked-art/time",                      failsWith "a text that is not a date"
                                                                   "import linked_art/time\nlet g : Document =\n  d = time/year \"81\"\n")
    , ("thru a year ends that year",                Lisp.compilesToJSON ("(document g (:r (+ " <> date "2020-02-29" <> " (thru (years 1)))))")
                                                                   "{\"r\": \"2021-12-31T23:59:59Z\"}")
    , ("days do not clip",                          Lisp.compilesToJSON ("(document g (:r (+ " <> date "2020-01-31" <> " (days 30))))")
                                                                   "{\"r\": \"2020-03-01T00:00:00Z\"}")
    , ("validate reads a timespan's four dates",    withTests 1 . property $
                                                    fmap (\out -> all (\k -> T.isInfixOf ("\"" <> k <> "\": \"1881-01-01T00:00:00Z\"") (TL.toStrict out)) dateKeys)
                                                         (validate "t.json" (timespan [ (k, "1881-01-01T00:00:00Z") | k <- dateKeys ]) defaultOptions)
                                                    === Right True)
    , ("and rejects one that is not a date",        withTests 1 . property $
                                                    either (T.isInfixOf "Invalid ISO 8601 Timestamp" . T.pack) (const False)
                                                           (validate "t.json" (timespan [("begin_of_the_begin", "hello")]) defaultOptions)
                                                    === True)
    , ("in each of the four keys",                  withTests 1 . property $
                                                    [ either (const True) (const False) (validate "t.json" (timespan [(k, "81-01-01T00:00:00Z")]) defaultOptions) | k <- dateKeys ]
                                                    === [True, True, True, True])

      -- A date is a string in date, never converted: asserted, it passes on as written, and
      -- shift moves it, reading it where it is used
    , ("a date passes on as written",               compilesToJSON "let g : Document =\n  r = \"2020-01-31T00:00:00Z\" :: Date\n"
                                                                   "{\"r\": \"2020-01-31T00:00:00Z\"}")
    , ("shift moves a date",                        Lisp.compilesToJSON ("(document g (:a (shift " <> date "2020-01-31" <> " (days 1)) :b (shift " <> date "2020-01-31" <> " (months 1))))")
                                                                   "{\"a\": \"2020-02-01T00:00:00Z\", \"b\": \"2020-02-29T00:00:00Z\"}")
    , ("a negative duration moves it back",         Lisp.compilesToJSON ("(document g (:r (shift " <> date "2020-03-31" <> " (months -1))))")
                                                                   "{\"r\": \"2020-02-29T00:00:00Z\"}")
    , ("through a thru, forwards",                  Lisp.compilesToJSON ("(document g (:r (shift " <> date "2020-01-31" <> " (thru (days 1)))))")
                                                                   "{\"r\": \"2020-02-01T23:59:59Z\"}")
    , ("on a string, unasserted",                   compilesToJSON "let g : Document =\n  r = shift \"2020-01-31T00:00:00Z\" (days 1)\n"
                                                                   "{\"r\": \"2020-02-01T00:00:00Z\"}")
    , ("a string that is no date is refused",       failsWith "actualRefinement = \"a text that is not a date\""
                                                              "let g : Document =\n  r = shift \"tomorrow\" (days 1)\n")
    , ("as is a value that is no duration",         Lisp.failsWith "role = ArgumentOf (Primitive \"shift\") 2"
                                                              ("(document g (:r (shift " <> date "2020-01-31" <> " 1)))"))
    , ("shift takes two operands",                  Lisp.failsWith "shift takes a date, then the duration"
                                                              ("(document g (:r (shift " <> date "2020-01-31" <> ")))"))

      -- The four shifts, each taking the date, then the duration, a magnitude: the direction,
      -- and whether through the end or the start of the largest unit, is the operation's
    , ("the four shifts of a date",                 compilesToJSON "let g : Document =\n  a = shift/forward \"2020-01-03T00:00:00Z\" (days 1)\n  b = shift/backward \"2020-01-03T00:00:00Z\" (days 1)\n  c = shift/forward_through \"2020-01-03T00:00:00Z\" (days 1)\n  d = shift/backward_through \"2020-01-03T00:00:00Z\" (days 1)\n"
                                                                   "{\"a\": \"2020-01-04T00:00:00Z\", \"b\": \"2020-01-02T00:00:00Z\", \"c\": \"2020-01-04T23:59:59Z\", \"d\": \"2020-01-02T00:00:00Z\"}")
    , ("months clip, forward and back",             compilesToJSON "let g : Document =\n  a = shift/forward \"2020-01-31T00:00:00Z\" (months 1)\n  b = shift/backward \"2020-03-31T00:00:00Z\" (months 1)\n"
                                                                   "{\"a\": \"2020-02-29T00:00:00Z\", \"b\": \"2020-02-29T00:00:00Z\"}")
    , ("a duration's parts apply largest first",    compilesToJSON "let g : Document =\n  a = shift/forward \"2020-01-31T00:00:00Z\" \"P1M1D\"\n"
                                                                   "{\"a\": \"2020-03-01T00:00:00Z\"}")
    , ("through a month, a year or an hour ends it", compilesToJSON "let g : Document =\n  a = shift/forward_through \"2020-01-31T00:00:00Z\" (months 0)\n  b = shift/forward_through \"2020-02-29T00:00:00Z\" (years 1)\n  c = shift/forward_through \"2020-01-03T10:00:00Z\" (hours 2)\n"
                                                                   "{\"a\": \"2020-01-31T23:59:59Z\", \"b\": \"2021-12-31T23:59:59Z\", \"c\": \"2020-01-03T12:59:59Z\"}")
    , ("a time of day is carried to the unit's end", compilesToJSON "let g : Document =\n  a = shift/forward_through \"2020-01-03T10:00:00Z\" (days 1)\n"
                                                                   "{\"a\": \"2020-01-04T23:59:59Z\"}")
    , ("and back through, to its start",            compilesToJSON "let g : Document =\n  a = shift/backward_through \"2020-01-03T10:00:00Z\" (days 1)\n  b = shift/backward_through \"2020-05-15T10:00:00Z\" (months 1)\n"
                                                                   "{\"a\": \"2020-01-02T00:00:00Z\", \"b\": \"2020-04-01T00:00:00Z\"}")
    , ("a shift refuses a negative duration",       failsWith "actualRefinement = \"a negative duration\""
                                                              "let g : Document =\n  a = shift/forward \"2020-01-31T00:00:00Z\" \"-P1D\"\n")
    , ("a shift never leaves the year 0 behind",    failsWith "expectedRefinement = \"a date from the year 0 on\""
                                                              "let g : Document =\n  a = shift/backward \"0001-01-01T00:00:00Z\" (years 2)\n")
    , ("nor does an old spelling's",                Lisp.failsWith "expectedRefinement = \"a date from the year 0 on\""
                                                              "(document g (:a (shift \"0001-01-01T00:00:00Z\" (years -2))))")
    , ("a string that is no date",                  failsWith "actualRefinement = \"a text that is not a date\""
                                                              "let g : Document =\n  a = shift/forward \"tomorrow\" (days 1)\n")
    , ("and a value that is no duration",           failsWith "expectedRefinement = \"Duration\", actualRefinement = \"Number\""
                                                              "let g : Document =\n  a = shift/forward \"2020-01-31T00:00:00Z\" 1\n")
    , ("date/before and date/after compare instants", compilesToJSON "let g : Document =\n  a = date/before \"2020-01-01T00:00:00Z\" \"2020-01-02T00:00:00Z\"\n  b = date/after \"2020-01-01T00:00:00Z\" \"2020-01-02T00:00:00Z\"\n  c = date/before \"2020-01-01T00:00:00Z\" \"2020-01-01T00:00:00Z\"\n"
                                                                   "{\"a\": true, \"b\": false, \"c\": false}")
    , ("the shifts warn of nothing",                compilesWithoutWarnings "let g : Document =\n  a = shift/forward \"2020-01-31T00:00:00Z\" (days 1)\n  b = shift/backward_through \"2020-01-31T00:00:00Z\" (days 1)\n")

      -- The old spellings still shift, each warned of with what replaces it
    , ("+ of a date and a duration is warned of",   warnsWith "'(+ date duration)' is now written 'shift/forward'"
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" + days 1\n")
    , ("in either order",                           compilesToJSON "let g : Document =\n  a = days 1 + \"2020-01-03T00:00:00Z\"\n"
                                                                   "{\"a\": \"2020-01-04T00:00:00Z\"}")
    , ("as - is",                                   warnsWith "'(- date duration)' is now written 'shift/backward'"
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" - days 1\n")
    , ("+ of thru, with the shift through",         warnsWith "'(+ date duration)' is now written 'shift/forward-through'"
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" + thru (days 1)\n")
    , ("- of thru, backward",                       warnsWith "'(- date duration)' is now written 'shift/backward-through'"
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" - thru (days 1)\n")
    , ("the old shift, either way",                 Lisp.warnsWith "'shift' is now written 'shift/forward or shift/backward'"
                                                              "(document g (:a (shift \"2020-01-03T00:00:00Z\" (days -1))))")
    , ("and through a thru, forward",               warnsWith "'shift' is now written 'shift/forward-through'"
                                                              "let g : Document =\n  a = shift \"2020-01-03T00:00:00Z\" (thru (days 1))\n")
    , ("the old spellings shift as the new",        Lisp.compilesToJSON "(document g (:a (shift \"2020-01-03T00:00:00Z\" (days -1)) :b (shift \"2020-01-03T00:00:00Z\" (thru (days 1))) :c (+ \"2020-01-03T00:00:00Z\" (thru (days 1))) :d (- \"2020-01-03T00:00:00Z\" (thru (days 1)))))"
                                                                   "{\"a\": \"2020-01-02T00:00:00Z\", \"b\": \"2020-01-04T23:59:59Z\", \"c\": \"2020-01-04T23:59:59Z\", \"d\": \"2020-01-02T00:00:00Z\"}")
    , ("+ of strings that are no date joins them",  compilesToJSON "let g : Document =\n  a = \"abc\" + \"P1D\"\n"
                                                                   "{\"a\": \"abcP1D\"}")
    , ("unwarned of as a shift",                    warnsWithout "shift" "let g : Document =\n  a = \"abc\" + \"P1D\"\n")
    , ("a thru outside a shift is unbound",         failsWith "ScopeError {variableName = \"thru\"}"
                                                              "let g : Document =\n  a = thru (days 1)\n")
    ]

    where
    date day = "#date \"" <> day <> "T00:00:00Z\""

    dateKeys = ["begin_of_the_begin", "end_of_the_begin", "begin_of_the_end", "end_of_the_end"]

    -- A JSON record holding a timespan of the given dates
    timespan pairs = "{\"timespan\": {" <> T.intercalate ", " [ "\"" <> k <> "\": \"" <> v <> "\"" | (k, v) <- pairs ] <> "}}"


-- A duration is a string in xsd:duration form, PnYnMnDTnHnMnS, and duration is a refinement of
-- string, as uri and date are. A unit writes one, a magnitude whose amount is whole but for
-- seconds; duration/add adds two part by part, and + joins them as it joins any strings.
durations :: Group
durations = Group "Durations: strings in xsd:duration form"
    [ ("a unit writes its duration",                compilesToJSON "let g : Document =\n  a = days 19\n  b = hours 3\n  c = seconds 1.5\n  d = months 0\n  e = years 2\n  f = minutes 5\n"
                                                                   "{\"a\": \"P19D\", \"b\": \"PT3H\", \"c\": \"PT1.5S\", \"d\": \"P0M\", \"e\": \"P2Y\", \"f\": \"PT5M\"}")
    , ("a fraction of a day is refused",            failsWith "expectedRefinement = \"Integer\", actualRefinement = \"a number with a fraction\""
                                                              "let g : Document =\n  a = days 1.5\n")
    , ("as is an amount that is not finite",        failsWith "expectedRefinement = \"Integer\", actualRefinement = \"a number that is not finite\""
                                                              "let g : Document =\n  a = days (100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.0 * 10)\n")
    , ("duration holds the magnitudes written as xsd:duration", compilesToJSON "let g : Document =\n  a = \"P19D\" ∈ Duration\n  b = \"P1Y2M3DT4H5M6.5S\" ∈ Duration\n  c = \"PT1.5S\" ∈ Duration\n  d = \"P0M\" ∈ Duration\n"
                                                                   "{\"a\": true, \"b\": true, \"c\": true, \"d\": true}")
    , ("and nothing else",                          compilesToJSON "let g : Document =\n  a = \"-P1D\" ∈ Duration\n  b = \"P\" ∈ Duration\n  c = \"PT\" ∈ Duration\n  d = \"P1DT\" ∈ Duration\n  e = \"P1W\" ∈ Duration\n  f = \"P1.5D\" ∈ Duration\n  g = 19 ∈ Duration\n"
                                                                   "{\"a\": false, \"b\": false, \"c\": false, \"d\": false, \"e\": false, \"f\": false, \"g\": false}")
    , ("a duration is a string",                    compilesToJSON "let g : Document =\n  a = \"P1D\" :: Duration\n  b = days 1 ∈ Text\n"
                                                                   "{\"a\": \"P1D\", \"b\": true}")
    , ("a string that is no duration fails",        failsWith "actualRefinement = \"a text that is not a duration\""
                                                              "let g : Document =\n  a = \"x\" :: Duration\n")
    , ("duration/add adds part by part",            compilesToJSON "let g : Document =\n  a = duration/add (days 1) (hours 2)\n  b = duration/add \"P1D\" \"P2D\"\n  c = duration/add (seconds 1.5) (seconds 1)\n"
                                                                   "{\"a\": \"P1DT2H\", \"b\": \"P3D\", \"c\": \"PT2.5S\"}")
    , ("a written duration reads back as written",  property $ do
                                                      written <- forAll genDuration
                                                      fmap D.renderDuration (D.parseDuration written) === Just written)
    , ("a negative one reads, and is marked",       withTests 1 . property $
                                                      fmap D.negative (D.parseDuration "-P1D") === Just True)
    ]

    where
    -- An xsd:duration as Ouro writes one: each part optional, at least one written, the time's
    -- after a T, and seconds whole or with a fraction that does not end in 0
    genDuration = do
        dateParts <- traverse part ["Y", "M", "D"]
        timeParts <- traverse part ["H", "M"]
        secs      <- Gen.maybe (Gen.choice [ whole, (\w f -> w <> "." <> f) <$> whole <*> fraction ])
        let date' = mconcat (concat dateParts)
            time' = mconcat (concat timeParts) <> maybe "" (<> "S") secs
        case (date', time') of
            ("", "") -> pure "P1D"
            (_, "")  -> pure ("P" <> date')
            _        -> pure ("P" <> date' <> "T" <> time')

    part unit = maybe [] (\n -> [n <> unit]) <$> Gen.maybe whole

    whole = T.pack . show <$> Gen.int (Range.linear 0 400)

    fraction = (\ds d -> T.pack (ds <> [d])) <$> Gen.string (Range.linear 0 2) Gen.digit <*> Gen.element ("123456789" :: String)


-- Source files are UTF-8 on every platform: a byte order mark is dropped, CRLF line endings
-- become LF, and bytes that are not UTF-8 are an error rather than garbled text.
encoding :: Group
encoding = Group "Encoding: source files are UTF-8"
    [ ("a UTF-8 file compiles",              withTests 1 . property $
                                                  shouldCompileTo (fixture "ouro/encoding.ouro") "encoding" (fixture "json/encoding.json"))
    , ("whatever the code page",             withTests 1 . property $ do
                                                  content <- evalIO (readSourceFile (fixture "ouro/encoding.ouro"))
                                                  fmap (T.isInfixOf "\201douard Manet") content === Right True)
    , ("names and keys can be any letters",  compilesToJSON "let café = \"x\"\nlet g : Document =\n  r     = café\n  naïve = 1\n"
                                                                 "{\"r\": \"x\", \"na\239ve\": 1}")
    , ("\955 is fn",                         compilesToJSON "let g : Document =\n  r = inc 1\n  where inc = fn x => x + 1\n"
                                                                 "{\"r\": 2}")
    , ("with a signature and a pattern",     Lisp.compilesToJSON "(document g (:r (map ((1 2) (3 4)) (\955 #number ((?a ?b)) (+ a b)))))"
                                                                 "{\"r\": [3, 7]}")
    , ("\955 can name a function, as fn",     Lisp.compilesToJSON "(define/procedure \955 (x) x) (document g (:r (fn 1)))"
                                                            "{\"r\": 1}")
    , ("\955x is an ordinary name",          compilesToJSON "let g : Document =\n  r = λx\n  where λx = 1\n"
                                                                 "{\"r\": 1}")

      -- The symbols of logic and sets are their names
    , ("\172 \8743 \8744 are not, and, or",  compilesToJSON "let g : Document =\n  a = not true\n  b = true and false\n  c = false or true\n"
                                                                 "{\"a\": false, \"b\": false, \"c\": true}")
    , ("\8704 \8707 \8708 are the quantifiers", Lisp.compilesToJSON "(document g (:a (\8704 (1 2) (gt ? 0)) :b (\8707 (1 2) (gt ? 1)) :c (\8708 (1 2) (gt ? 5))))"
                                                                    "{\"a\": true, \"b\": true, \"c\": true}")
    , ("\8746 \8745 \8726 \8838 are the set operations", compilesToJSON "let g : Document =\n  a = union [ 1 ] [ 2 ]\n  b = intersect [ 1 | 2 ] [ 2 ]\n  c = setminus [ 1 | 2 ] [ 2 ]\n  d = subset [ 1 ] [ 1 | 2 ]\n"
                                                                            "{\"a\": [1, 2], \"b\": [2], \"c\": [1], \"d\": true}")
    , ("messages name the word",             Lisp.failsWith "'and' is read by its syntax before any name is bound"
                                                            "(define/procedure \8743 (x) x) (document g (:r 1))")
    , ("\8743x is an ordinary name",         Lisp.compilesToJSON "(document g (let ($\8743x 1) (:r \8743x)))"
                                                                 "{\"r\": 1}")
    , ("= and /= are eq and neq",            compilesToJSON "let g : Document =\n  a = 1 == 1\n  b = 1 != 2\n  d = 3\n        | Eq 3 = \"three\"\n        | otherwise = \"other\"\n"
                                                                 "{\"a\": true, \"b\": true, \"d\": \"three\"}")
    , ("\8899 \8898 are unions and intersections", compilesToJSON "let g : Document =\n  a = unions [ [ 1 ] | [ 2 ] ]\n  b = intersections [ [ 1 | 2 ] | [ 2 ] ]\n"
                                                                      "{\"a\": [1, 2], \"b\": [2]}")
    , ("UTF-8 is decoded",                   decodesTo [0xC3, 0x89, 0x64] "\201d")
    , ("a byte order mark is dropped",       decodesTo [0xEF, 0xBB, 0xBF, 0x61] "a")
    , ("CRLF becomes LF",                    decodesTo [0x61, 0x0D, 0x0A, 0x62] "a\nb")
    , ("a lone CR is kept",                  decodesTo [0x61, 0x0D, 0x62] "a\rb")
    , ("other bytes are an error",           withTests 1 . property $
                                                  assert (either (T.isInfixOf "is not valid UTF-8") (const False)
                                                                 (decodeSource "t.ouro" (BS.pack [0x61, 0xE9]))))
    ]
    where
    decodesTo bytes expected = withTests 1 . property $
        decodeSource "t.ouro" (BS.pack bytes) === Right expected


-- A file that ends with a delimiter still open is reported at that delimiter, the innermost
-- one still open, in the file it is in. The token stream has no position past its end, and
-- once reported this as "unknown-source" 1:1, which the CLI then crashed trying to read.
endOfFile :: Group
endOfFile = Group "Unclosed delimiters: a file that ends early"
    [ ("a graph left open",                  unclosedAt (1, 1)  "')'" "(document g (:r 1)")
    , ("the innermost delimiter still open", unclosedAt (1, 13) "')'" "(document g (:r (array 1 2)")
    , ("a key with no value",                unclosedAt (1, 13) "')'" "(document g (:r")
    , ("a property with no subject",         unclosedAt (1, 13) "')'" "(document g (:r #string")
    , ("a definition with no name",          unclosedAt (1, 1)  "')'" "(define/procedure")
    , ("a parameter list left open",         unclosedAt (1, 21) "')'" "(define/procedure f (x y")
    , ("an import left open",                unclosedAt (1, 1)  "')'" "(import linked-art/base")
    , ("on its line, in a later form",       unclosedAt (3, 3)  "')'" "(document a (:r 1))\n(document b\n  (:r (array 1)")
    , ("in an imported module, in its file", Lisp.importsFailAt "SYN0001" ("open.ouro", 2, 1) ["')' to close this", "the end of the file"] [("open", "(export f)\n(define/procedure f () 1")]
                                                           "(import open) (document g (:r (open/f)))")
    , ("a string left open, at its opening quote", Lisp.importsFailAt "SYN0000" ("inline-test", 1, 17) ["This string is never closed"] []
                                                           "(document g (:r \"open))")
    , ("on its own line",                    Lisp.importsFailAt "SYN0000" ("inline-test", 2, 7) ["the file ends before its closing"] []
                                                           "(document g\n  (:r \"open\n more))")
    , ("a closed string is not affected",    compilesToJSON "let g : Document =\n  r = \"x\"\n  s = \"y\"\n"
                                                           "{\"r\": \"x\", \"s\": \"y\"}")
    ]
    where
    -- An unclosed delimiter is the Lisp's, going with it: ML's blocks close by their layout
    unclosedAt (line, column) closer = Lisp.importsFailAt "SYN0001" ("inline-test", line, column) [closer <> " to close this", "the end of the file"] []


-- A string is written as a JSON string: quotes, backslashes and control characters are
-- escaped, and every other character is written as it is. This fixed gap 19.
strings :: Group
strings = Group "Strings: escaped in the output"
    [ ("a quote is escaped",                     emitsExactly "let g : Document =\n  quote = \"say \\\"hi\\\"\"\n"
                                                              "\"quote\": \"say \\\"hi\\\"\"")
    , ("a backslash is escaped",                 emitsExactly "let g : Document =\n  slash = \"a\\\\b\"\n"
                                                              "\"slash\": \"a\\\\b\"")
    , ("a newline is escaped",                   emitsExactly "let g : Document =\n  newline = \"a\\nb\"\n"
                                                              "\"newline\": \"a\\nb\"")
    , ("a tab is escaped",                       emitsExactly "let g : Document =\n  tab = \"a\\tb\"\n"
                                                              "\"tab\": \"a\\tb\"")
    , ("other control characters are \\u escapes", emitsExactly "let g : Document =\n  bell = \"a\\u{1}b\"\n"
                                                              "\"bell\": \"a\\u0001b\"")
    , ("other characters are written as they are", emitsExactly "let g : Document =\n  r = \"café\"\n"
                                                              "\"r\": \"caf\233\"")
    , ("validate keeps an escaped quote",        withTests 1 . property $
                                                  fmap (T.isInfixOf "\"k\": \"a\\\"b\"" . TL.toStrict)
                                                       (validate "t.json" "{\"k\": \"a\\\"b\"}" defaultOptions)
                                                  === Right True)
      -- validate reads JSON's escapes (gap 21)
    , ("validate reads a \\u escape",            validatesTo "{\"k\": \"caf\\u00e9\"}"       "\"k\": \"caf\233\"")
    , ("and an escaped slash",                   validatesTo "{\"k\": \"a\\/b\"}"            "\"k\": \"a/b\"")
    , ("and a surrogate pair, as one character", validatesTo "{\"k\": \"\\uD83D\\uDE00\"}"   "\"k\": \"\128512\"")
    , ("and an escaped newline, written escaped", validatesTo "{\"k\": \"a\\nb\"}"           "\"k\": \"a\\nb\"")
    , ("a Haskell escape is an error",           rejects "{\"k\": \"\\x41\"}"        "is not a JSON escape")
    , ("so is a lone low surrogate",             rejects "{\"k\": \"\\uDE00\"}"      "alone it is not a character")
    , ("and a high one without its low half",    rejects "{\"k\": \"\\uD83Dx\"}"     "followed by its low surrogate")
    , ("and a raw control character",            rejects "{\"k\": \"a\tb\"}"         "is written escaped, as \\u0009")
    ]

    where
    validatesTo json expected = withTests 1 . property $
                                fmap (T.isInfixOf expected . TL.toStrict) (validate "t.json" json defaultOptions)
                                === Right True

    rejects json message      = withTests 1 . property $
                                either (T.isInfixOf message . T.pack) (const False) (validate "t.json" json defaultOptions)
                                === True


-- The string built-ins each take the string first, so -> threads through them. to-string
-- writes a value as the JSON output does; the rest take Strings apart and put them together.
stringBuiltins :: Group
stringBuiltins = Group "Strings: built-ins, each taking the string first"
    [ -- to-string
      ("to-string writes a Number as the output does", Lisp.compilesToJSON "(document g (:a (to-string 42) :b (to-string 4.9) :c (to-string 123456789) :d (to-string -0.5) :e (to-string (+ 0.1 0.2))))"
                                                                   "{\"a\": \"42\", \"b\": \"4.9\", \"c\": \"123456789\", \"d\": \"-0.5\", \"e\": \"0.30000000000000004\"}")
    , ("and a Boolean, a String, a URI and a Date",   compilesToJSON "let g : Document =\n  a = to_string true\n  b = to_string \"x\"\n  c = to_string (\"https://a.org/1\" :: Uri)\n  d = to_string (\"1642-01-01T00:00:00Z\" :: Date)\n"
                                                                   "{\"a\": \"true\", \"b\": \"x\", \"c\": \"https://a.org/1\", \"d\": \"1642-01-01T00:00:00Z\"}")
    , ("so a number can be part of an id",          compilesToJSON "let g : Document =\n  id = \"https://a.org/coin/\" + to_string 7\n"
                                                                   "{\"id\": \"https://a.org/coin/7\"}")
    , ("a Record has no single text",               failsWith "role = ArgumentOf (Primitive \"to-string\") 1"
                                                              "let g : Document =\n  r = to_string (a = 1)\n")
    , ("to-string takes one argument",              failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = to_string 1 2\n")
    , ("an error in an argument is passed on",      failsWith "a Number + a String"
                                                              "let g : Document =\n  r = to_string (1 + \"a\")\n")

      -- split and join
    , ("split takes a String apart at a separator",  compilesToJSON "let g : Document =\n  a = split \"Manet, Monet\" \", \"\n  b = split \"Manet\" \",\"\n  c = split \"a,,b\" \",\"\n"
                                                                   "{\"a\": [\"Manet\", \"Monet\"], \"b\": [\"Manet\"], \"c\": [\"a\", \"\", \"b\"]}")
    , ("a separator is at least one character",     failsWith "a separator of at least one character"
                                                              "let g : Document =\n  r = split \"abc\" \"\"\n")
    , ("join puts Strings together with a separator", compilesToJSON "let g : Document =\n  a = join [ \"a\" | \"b\" ] \", \"\n  b = join [ ] \"-\"\n  c = join (split \"a b\" \" \") \"-\"\n"
                                                                   "{\"a\": \"a, b\", \"b\": \"\", \"c\": \"a-b\"}")
    , ("join takes only Strings",                   failsWith "role = ArgumentOf (Primitive \"join\") 1"
                                                              "let g : Document =\n  r = join [ 1 | 2 ] \",\"\n")
    , ("so a Number is written with to-string first", compilesToJSON "let g : Document =\n  r = join (map [ 1 | 2 | 3 ] to_string) \"-\"\n"
                                                                   "{\"r\": \"1-2-3\"}")

      -- case and white space
    , ("upper-case, lower-case and trim",           compilesToJSON "let g : Document =\n  a = upper_case \"dutch\"\n  b = lower_case \"MANET\"\n  c = trim \"  Manet  \"\n"
                                                                   "{\"a\": \"DUTCH\", \"b\": \"manet\", \"c\": \"Manet\"}")
    , ("each takes a String",                       failsWith "role = ArgumentOf (Primitive \"upper-case\") 1"
                                                              "let g : Document =\n  r = upper_case 1\n")
    , ("they thread, the string first",             compilesToJSON "let g : Document =\n  r = \"  dutch \" |> trim |> upper_case\n"
                                                                   "{\"r\": \"DUTCH\"}")

      -- starts-with and ends-with
    , ("starts-with and ends-with",                 compilesToJSON "let g : Document =\n  a = starts_with \"https://a.org\" \"https\"\n  b = ends_with \"C-0042\" \"42\"\n  c = starts_with \"a\" \"abc\"\n"
                                                                   "{\"a\": true, \"b\": true, \"c\": false}")

      -- slice
    , ("slice takes characters from start up to end", Lisp.compilesToJSON "(document g (:a (slice \"C-0042\" 2 6) :b (slice \"C-0042\" -4 6) :c (slice \"C-0042\" 2 -1) :d (slice \"C-0042\" 0 0)))"
                                                                   "{\"a\": \"0042\", \"b\": \"0042\", \"c\": \"004\", \"d\": \"\"}")
    , ("an index outside the String is an error",   failsWith "a start and an end within the String's 6 characters"
                                                              "let g : Document =\n  r = slice \"C-0042\" 2 9\n")
    , ("as is an end before the start",             failsWith "the start first"
                                                              "let g : Document =\n  r = slice \"C-0042\" 4 2\n")
    , ("an index is a whole number",                failsWith "expectedRefinement = \"Integer\", actualRefinement = \"a number with a fraction\""
                                                              "let g : Document =\n  r = slice \"abc\" 0.5 1\n")

      -- pad-start
    , ("pad-start pads to a width",                 compilesToJSON "let g : Document =\n  a = pad_start \"42\" 4 \"0\"\n  b = pad_start \"12345\" 4 \"0\"\n"
                                                                   "{\"a\": \"0042\", \"b\": \"12345\"}")
    , ("with one character",                        failsWith "one character to pad with"
                                                              "let g : Document =\n  r = pad_start \"42\" 4 \"00\"\n")
    , ("so an accession number can be built",       compilesToJSON "let g : Document =\n  r = \"C-\" + pad_start (to_string 7) 4 \"0\"\n"
                                                                   "{\"r\": \"C-0007\"}")

      -- Building strings: + joins two, -> threads the pieces in one by one
    , ("a string of many pieces is built with ->",  compilesToJSON "let g : Document =\n  r = \"https://example.org/\" |> (+) kind |> (+) \"/\" |> (+) slug\n  where kind = \"place\"\n        slug = \"amsterdam\"\n"
                                                                   "{\"r\": \"https://example.org/place/amsterdam\"}")
    , ("a hole puts the value second",              Lisp.compilesToJSON "(document g (:r (-> 7 (to-string) (pad-start 4 \"0\") (+ \"C-\" ?))))"
                                                                   "{\"r\": \"C-0007\"}")
    , ("an Array of pieces is folded from \"\"",    compilesToJSON "let g : Document =\n  r = [ \"https://example.org/\" | kind ] |> fold \"\" (+)\n  where kind = \"place\"\n"
                                                                   "{\"r\": \"https://example.org/place\"}")
    , ("or joined with a separator",                compilesToJSON "let g : Document =\n  r = [ \" Manet\" | \"Proust \" ] |> map trim |> join \", \"\n"
                                                                   "{\"r\": \"Manet, Proust\"}")

      -- ranges, Haskell's, both ends included
    , ("a range counts from start to end",          Lisp.compilesToJSON "(document g (:a (1..5) :b (0..0) :c (5..1) :d (-2..2)))"
                                                                   "{\"a\": [1, 2, 3, 4, 5], \"b\": [0], \"c\": [], \"d\": [-2, -1, 0, 1, 2]}")
    , ("its ends are expressions",                  compilesToJSON "let g : Document =\n  a = [1 .. n]\n  b = [1 .. len xs]\n  c = [1 .. 2]\n  where n  = 3\n        xs = [ \"a\" | \"b\" ]\n"
                                                                   "{\"a\": [1, 2, 3], \"b\": [1, 2], \"c\": [1, 2]}")
    , ("so numbered ids need no list",              compilesToJSON "let g : Document =\n  r = map [1 .. 3] (fn n => \"C-\" + pad_start (to_string n) 4 \"0\")\n"
                                                                   "{\"r\": [\"C-0001\", \"C-0002\", \"C-0003\"]}")
    , ("an end is a whole number",                  failsWith "a whole number at each end of a range"
                                                              "let g : Document =\n  r = [1 .. 2.5]\n")
    , ("a range is alone in its parentheses",       Lisp.failsWith "A range is written (start..end)"
                                                              "(document g (:r (1..2..3)))")
    , ("with an end on each side",                  Lisp.failsWith "A range is written (start..end)"
                                                              "(document g (:r (..5)))")
    , ("and is no item of a record",                Lisp.failsWith "A range is written (start..end)"
                                                              "(document g (:r 1..5))")
    , ("a lone dot is still no token",              Lisp.failsWith "Unexpected token: '.'"
                                                              "(document g (:r (1.5.)))")
    , ("two numbers before .. count in steps",      Lisp.compilesToJSON "(document g (:a (2 4 .. 10) :b (5 4 .. 1) :c (1 3 .. 6) :d (1 2 .. 0)))"
                                                                   "{\"a\": [2, 4, 6, 8, 10], \"b\": [5, 4, 3, 2, 1], \"c\": [1, 3, 5], \"d\": []}")
    , ("a step of 0 would never end",               Lisp.failsWith "a second number different from the first"
                                                              "(document g (:r (1 1 .. 5)))")

      -- zip
    , ("zip pairs two Arrays",                      compilesToJSON "let g : Document =\n  a = zip [ 1 | 2 ] [ \"a\" | \"b\" ]\n  b = zip [ ] [ ]\n"
                                                                   "{\"a\": [[1, \"a\"], [2, \"b\"]], \"b\": []}")
    , ("so a range numbers a list",                 Lisp.compilesToJSON "(document g (:r (map (zip (1..2) (3.72 3.36)) (fn ((?n ?grams)) (:n n :grams grams)))))"
                                                                   "{\"r\": [{\"n\": 1, \"grams\": 3.72}, {\"n\": 2, \"grams\": 3.36}]}")
    , ("Arrays of different lengths are an error",  failsWith "two Arrays of the same length"
                                                              "let g : Document =\n  r = zip [1 .. 3] [ \"a\" | \"b\" ]\n")
    , ("zip takes Arrays",                          failsWith "role = ArgumentOf (Primitive \"zip\") 2"
                                                              "let g : Document =\n  r = zip [ 1 | 2 ] \"ab\"\n")

      -- replace-all
    , ("replace-all replaces every one",            compilesToJSON "let g : Document =\n  r = replace_all \"a b c\" \" \" \"-\"\n"
                                                                   "{\"r\": \"a-b-c\"}")
    , ("of at least one character",                 failsWith "a String of at least one character to replace"
                                                              "let g : Document =\n  r = replace_all \"abc\" \"\" \"-\"\n")
    ]


-- not negates; exists, forall and filter call a function on each element, as map does,
-- and exists and forall stop at the element that decides; contains and distinct compare as eq
-- does; has and get-or walk a path as get does, and tell a missing key from an error; image
-- reads a path as a set, through Arrays.
logicAndCollections :: Group
logicAndCollections = Group "Built-ins: logic, arrays and records"
    [ ("not negates",                            compilesToJSON "let g : Document =\n  a = not true\n  b = not false\n"
                                                                "{\"a\": false, \"b\": true}")
    , ("not needs a Boolean",                    failsWith "expectedRefinement = \"Boolean\""
                                                           "let g : Document =\n  r = not 1\n")
    , ("not takes one operand",                  failsWith "nameOfFunc = \"not\""
                                                           "let g : Document =\n  r = not true false\n")

      -- exists, forall and filter
    , ("exists finds an element",                Lisp.compilesToJSON "(document g (:r (exists (1 2 3) (gt ? 2))))"
                                                                "{\"r\": true}")
    , ("exists of nothing is false",             Lisp.compilesToJSON "(document g (:r (exists () (gt ? 2))))"
                                                                "{\"r\": false}")
    , ("forall checks each element",             Lisp.compilesToJSON "(document g (:a (forall (1 2 3) (gt ? 0)) :b (forall (1 2 3) (gt ? 1))))"
                                                                "{\"a\": true, \"b\": false}")
    , ("forall of nothing is true",              Lisp.compilesToJSON "(document g (:r (forall () (gt ? 2))))"
                                                                "{\"r\": true}")
    , ("exists stops at the deciding element",   compilesToJSON "let g : Document =\n  r = exists [ \"ab\" | 5 ] (fn x => len x > 1)\n"
                                                                "{\"r\": true}")
    , ("forall stops at the deciding element",   compilesToJSON "let g : Document =\n  r = forall [ \"ab\" | 5 ] (fn x => len x > 5)\n"
                                                                "{\"r\": false}")
    , ("none is not exists",                     Lisp.compilesToJSON "(document g (:r (not (exists (1 2) (eq ? 3)))))"
                                                                "{\"r\": true}")
    , ("omits is true when no element answers true", Lisp.compilesToJSON "(document g (:a (omits (1 2) (gt ? 2)) :b (omits (1 5) (gt ? 2))))"
                                                                    "{\"a\": true, \"b\": false}")
    , ("omits of nothing is true",               Lisp.compilesToJSON "(document g (:r (omits () (gt ? 2))))"
                                                                "{\"r\": true}")
    , ("omits stops at the deciding element",    compilesToJSON "let g : Document =\n  r = omits [ \"ab\" | 5 ] (fn x => len x > 1)\n"
                                                                "{\"r\": false}")
    , ("omits finds no contradiction",           Lisp.compilesToJSON "(document g (let ($book (:tp46 (\"a\" \"b\") :ntp46 (\"c\"))) (:r (omits (get-or book () tp46) (contains (get-or book () ntp46) ?)))))"
                                                                "{\"r\": true}")
    , ("omits needs a function",                 failsWith "a function for omits to call"
                                                           "let g : Document =\n  r = omits [ 1 | 2 ] 1\n")
    , ("omits can name a function",              compilesToJSON "let omits x = x\nlet g : Document =\n  r = omits 1\n"
                                                           "{\"r\": 1}")
    , ("filter keeps the matching elements",     Lisp.compilesToJSON "(document g (:r (filter (1 2 3) (gt ? 1))))"
                                                                "{\"r\": [2, 3]}")
    , ("filter with has",                        compilesToJSON "let g : Document =\n  r = filter [ (name = \"a\") | (id = 1) ] (fn p => has p name)\n"
                                                                "{\"r\": [{\"name\": \"a\"}]}")
    , ("a hole for the array",                   Lisp.compilesToJSON "(document g (let ($big (exists ? (gt ? 2))) (:r (big (1 5)))))"
                                                                "{\"r\": true}")
    , ("the answer must be a Boolean",           Lisp.failsWith "expectedRefinement = \"Boolean\""
                                                           "(document g (:r (exists (1 2) (+ ? 1))))")
    , ("exists needs a function",                failsWith "a function for exists to call"
                                                           "let g : Document =\n  r = exists [ 1 | 2 ] 1\n")
    , ("forall needs an Array",                  Lisp.failsWith "an Array for forall to go through"
                                                           "(document g (:r (forall 5 (gt ? 1))))")
    , ("a malformed filter is an error",         Lisp.failsWith "filter is written (filter array f)"
                                                           "(document g (:r (filter (gt ? 1))))")
    , ("exists can name a function",             compilesToJSON "let exists x = x\nlet g : Document =\n  r = exists 1\n"
                                                           "{\"r\": 1}")

      -- contains and distinct
    , ("contains looks in an Array",             compilesToJSON "let g : Document =\n  a = contains [ 1 | 2 | 3 ] 2\n  b = contains [ 1 | 2 ] 5\n"
                                                                "{\"a\": true, \"b\": false}")
    , ("contains compares records by value",     compilesToJSON "let g : Document =\n  r = contains [ (a = 1) ] (a = 1)\n"
                                                                "{\"r\": true}")
    , ("contains looks in a String",             compilesToJSON "let g : Document =\n  a = contains \"Amsterdam\" \"dam\"\n  b = contains \"Amsterdam\" \"x\"\n"
                                                                "{\"a\": true, \"b\": false}")
    , ("contains cannot compare functions",      failsWith "functions cannot be compared"
                                                           "let g : Document =\n  r = contains [ (fn x => x) ] 1\n")
    , ("contains needs an Array or a String",    failsWith "role = ArgumentOf (Primitive \"contains\") 1"
                                                           "let g : Document =\n  r = contains 5 1\n")
    , ("distinct keeps the first of each",       compilesToJSON "let g : Document =\n  r = distinct [ 1 | 2 | 1 | 3 | 2 ]\n"
                                                                "{\"r\": [1, 2, 3]}")
    , ("distinct of nothing is nothing",         compilesToJSON "let g : Document =\n  r = distinct [ ]\n"
                                                                "{\"r\": []}")
    , ("distinct needs an Array",                failsWith "role = ArgumentOf (Primitive \"distinct\") 1"
                                                           "let g : Document =\n  r = distinct \"aa\"\n")

      -- has and get-or
    , ("has follows a path",                     compilesToJSON "let g : Document =\n  a = has (x = (y = 1)) x y\n  b = has (x = 1) z\n"
                                                                "{\"a\": true, \"b\": false}")
    , ("has reports a path through a value",     failsWith "a Record to look up"
                                                           "let g : Document =\n  r = has (x = 1) x y\n")
    , ("get-or gives the value when it is there", compilesToJSON "let g : Document =\n  r = get_or (x = 1) \"none\" x\n"
                                                                 "{\"r\": 1}")
    , ("get-or gives the default when it is not", compilesToJSON "let g : Document =\n  a = get_or (x = 1) \"none\" z\n  b = get_or (x = (y = 1)) 0 x z\n"
                                                                 "{\"a\": \"none\", \"b\": 0}")
    , ("get-or evaluates the default only when used", compilesToJSON "let g : Document =\n  r = get_or (x = 1) (get [ ] 5) x\n"
                                                                     "{\"r\": 1}")
    , ("a malformed get-or is an error",         failsWith "get-or is written (get-or record default key ...)"
                                                           "let g : Document =\n  r = get_or (x = 1) 1\n")
      -- A default cannot tell a missing key from one that holds it, so a check that a value is
      -- empty reads a missing key as empty; has, under and, tells them apart without reading it
    , ("get-or reads a missing key as its default", compilesToJSON "let g : Document =\n  a = get_or (x = 1) [ ] found == [ ]\n  b = get_or (found = [ ]) [ ] found == [ ]\n"
                                                                 "{\"a\": true, \"b\": true}")
    , ("has under and tells them apart",         compilesToJSON "let found_nothing (s : Record) : Boolean = has s found and get s found == [ ]\nlet g : Document =\n  a = found_nothing (x = 1)\n  b = found_nothing (found = [ ])\n  c = found_nothing (found = [ \"A. Reid\" ])\n"
                                                                "{\"a\": false, \"b\": true, \"c\": false}")

      -- Retired until 0.10.0.0: get-or, and a path or an index in get or has, each read one key;
      -- get of one key, has of one key and image's paths are not warned of
    , ("get-or is warned of",                    warnsWith "'get-or' is now written 'image, or case with otherwise'"
                                                           "let g : Document =\n  r = get_or (x = 1) 0 x\n")
    , ("get is warned of, a binder in its place", warnsWith "'get' is now written 'a binder where the record is asked: <r \8866 <k \8614 ?v>>, or ((\8712 <k \8614 ?v>) \8230)'"
                                                           "let g : Document =\n  r = get (x = 1) x\n")
    , ("with a path or an index alike",          warnsWith "'get' is now written"
                                                           "let g : Document =\n  a = get (x = (y = 1)) x y\n  b = get [ 1 | 2 ] 0\n")
    , ("a path in has is warned of",             warnsWith "'a path in has' is now written 'has of one key, and a nested type, <a \8614 (has b)>'"
                                                           "let g : Document =\n  r = has (x = (y = 1)) x y\n")
    , ("as is an index in has",                  warnsWith "'an index in has' is now written 'a position in a type, <0 \8614 value>'"
                                                           "let g : Document =\n  r = has [ 1 | 2 ] 0\n")
    , ("has of one key is not",                  compilesWithoutWarnings "let g : Document =\n  b = has (x = 1) x\n")
    , ("nor is image's path",                    compilesWithoutWarnings "let g : Document =\n  r = image (x = (y = 1)) x y\n")

      -- Retired until 0.10.0.0: (record :k p), and record patterns, which a refinement with
      -- binders asks; array patterns wait for size and slices, a record's rest for anything
    , ("(record :k p) is warned of",             Lisp.warnsWith "'(record :k p)' is now written '(record <k \8614 p>)'"
                                                           "(define/procedure f ⊢ number (<r ⊢ (record :x number)>) 1) (document g (:r (f (make record :x 1))))")
    , ("(record <k ↦ p>) is not",                compilesWithoutWarnings "let f (r : Record x -> Number ..) : Number = 1\nlet g : Document =\n  r = f (x = 1)\n")
    , ("a record pattern in case is warned of",  Lisp.warnsWith "'a record pattern' is now written 'a refinement asked of the record: ((\8712 (record <k \8614 ?v>)) \8230)'"
                                                           "(document g (:r (case (make record :x 1) ((:x ?v) v) (otherwise 0))))")
    , ("as is a procedure's pattern parameter",  Lisp.warnsWith "'a record pattern' is now written 'a binder in the parameter's type: <r \8866 (record <k \8614 ?v>)>'"
                                                           "(define/procedure f ((:x ?v)) v) (document g (:r (f (make record :x 1))))")
      -- A fn's record pattern is the Lisp's, going with it
    , ("and a fn's",                             Lisp.warnsWith "'a record pattern' is now written 'a binder in the parameter's type"
                                                           "(document g (:r (map (make array (make record :x 1)) (fn ((:x ?v)) v))))")
    , ("an array pattern is not, yet",           compilesWithoutWarnings "let g : Document =\n  r = [ 1 | 2 ]\n        | [?a | ?b] = a\n        | otherwise = 0\n")
    , ("nor a record pattern with a rest",       Lisp.compilesWithoutWarnings "(document g (:r (case (make record :x 1 :y 2) ((:x ?v ?..rest) rest) (otherwise 0))))")
    , ("nor a branch asking a refinement",       compilesWithoutWarnings "let g : Document =\n  r = (x = 1)\n        | Record x -> ?v = v\n        | otherwise = 0\n")

      -- indexes in paths
    , ("get takes an index into an Array",       compilesToJSON "let g : Document =\n  r = get (k = [ (a = 1) | (a = 2) ]) k 1 a\n"
                                                                "{\"r\": 2}")
    , ("a negative index counts from the end",   Lisp.compilesToJSON "(document g (:r (get (:k (1 2 3)) k -1)))"
                                                                "{\"r\": 3}")
    , ("an index past the end is an error",      failsWith "Index"
                                                           "let g : Document =\n  r = get (k = [ 1 | 2 ]) k 5\n")
    , ("an index needs an Array",                failsWith "an Array to take element 0 of"
                                                           "let g : Document =\n  r = get (k = (a = 1)) k 0\n")
    , ("an index is a whole number",             failsWith "a whole number to index an Array with"
                                                           "let g : Document =\n  r = get (k = [ 1 | 2 ]) k 0.5\n")
    , ("a key on an Array suggests an index",    failsWith "or read 'a' from every element with image"
                                                           "let g : Document =\n  r = get (k = [ (a = 1) ]) k a\n")
    , ("has is false past the end",              compilesToJSON "let g : Document =\n  a = has (k = [ 1 | 2 ]) k 1\n  b = has (k = [ 1 | 2 ]) k 2\n"
                                                                "{\"a\": true, \"b\": false}")
    , ("get-or gives the default past the end",  compilesToJSON "let g : Document =\n  r = get_or (k = [ ]) 0 k 0\n"
                                                                "{\"r\": 0}")
    , ("image takes no index",                   failsWith "a set has no positions"
                                                           "let g : Document =\n  r = image (k = [ 1 | 2 ]) k 0\n")
    , ("a hole cannot stand for an index",       Lisp.failsWith "a hole cannot stand for a key or an index"
                                                           "(document g (let ($at (get (1 2) ?)) (:r (at 0))))")
    , ("nor a named hole for a key",             Lisp.failsWith "a hole cannot stand for a key or an index"
                                                           "(document g (let ($at (has (:a 1) ?k)) (:r (at 1))))")

      -- image reads a path as a set
    , ("image follows a path through Arrays",    compilesToJSON "let g : Document =\n  r = image (part = [ (k = [ 1 | 2 ]) | (k = [ 2 | 3 ]) ]) part k\n"
                                                                "{\"r\": [1, 2, 3]}")
    , ("image of a single value is one element", compilesToJSON "let g : Document =\n  r = image (k = 1) k\n"
                                                                "{\"r\": [1]}")
    , ("a missing key adds nothing",             compilesToJSON "let g : Document =\n  a = image (part = [ (k = 1) | (x = 2) ]) part k\n  b = image (x = 1) k\n"
                                                                "{\"a\": [1], \"b\": []}")
    , ("image starts from an Array",             compilesToJSON "let g : Document =\n  r = image [ (k = 1) | (k = 2) ] k\n"
                                                                "{\"r\": [1, 2]}")
    , ("image compares records by value",        compilesToJSON "let g : Document =\n  r = image (p = [ (t = (id = 1)) | (t = (id = 1)) ]) p t\n"
                                                                "{\"r\": [{\"id\": 1}]}")
    , ("image compares kinds by id",             compilesToJSON "let g : Document =\n  r = image (p = [ (t = [ (id = \"a\"; _label = \"x\") ]) | (t = [ (id = \"a\"; _label = \"y\") ]) ]) p t id\n"
                                                                "{\"r\": [\"a\"]}")
    , ("image takes a hole",                     Lisp.compilesToJSON "(document g (:r (map ((:k 1) (:k (2 3))) (image ? k))))"
                                                                "{\"r\": [[1], [2, 3]]}")
    , ("image reports a value on the way",       failsWith "a Record to follow 'j' from"
                                                           "let g : Document =\n  r = image (k = 1) k j\n")
    , ("image keeps errors",                     failsWith "Index"
                                                           "let g : Document =\n  r = image (p = [ (k = get [ ] 5) ]) p k\n")
    , ("a malformed image is an error",          failsWith "image is written (image record key ...)"
                                                           "let g : Document =\n  r = image (k = 1)\n")
    , ("image can name a function",              compilesToJSON "let image x = x\nlet g : Document =\n  r = image 1\n"
                                                           "{\"r\": 1}")

      -- union, intersect and setminus treat Arrays as sets
    , ("union joins without repeats",            compilesToJSON "let g : Document =\n  a = union [ 1 | 2 ] [ 2 | 3 ]\n  b = union [ 1 | 1 ] [ ]\n"
                                                                "{\"a\": [1, 2, 3], \"b\": [1]}")
    , ("intersect keeps what both share",        compilesToJSON "let g : Document =\n  a = intersect [ 1 | 2 | 3 ] [ 3 | 2 | 4 ]\n  b = intersect [ 1 | 2 ] [ 3 ]\n"
                                                                "{\"a\": [2, 3], \"b\": []}")
    , ("setminus removes the second",            compilesToJSON "let g : Document =\n  a = setminus [ 1 | 2 | 3 ] [ 2 ]\n  c = setminus [ 1 | 1 | 2 ] [ ]\n"
                                                                "{\"a\": [1, 3], \"c\": [1, 2]}")
    , ("a set operation takes two sets",         failsWith "union takes two Arrays: union [1 2] [2 3] is every value of either. For more, unions takes one Array of them: unions [a | b | c]."
                                                           "let g : Document =\n  r = union [ 1 ] [ 2 ] [ 1 | 3 ]\n")
    , ("many sets are unions over an Array",     compilesToJSON "let g : Document =\n  a = unions [ [ 1 ] | [ 2 ] | [ 1 | 3 ] ]\n  b = intersections [ [ 1 | 2 | 3 ] | [ 2 | 3 ] | [ 3 ] ]\n"
                                                                "{\"a\": [1, 2, 3], \"b\": [3]}")
    , ("sets compare records by value",          compilesToJSON "let g : Document =\n  r = intersect [ (a = 1) | (b = 2) ] [ (a = 1) ]\n"
                                                                "{\"r\": [{\"a\": 1}]}")
    , ("set operations take holes",              Lisp.compilesToJSON "(document g (:r (map ((1 2) (2 3)) (setminus ? (2)))))"
                                                                "{\"r\": [[1], [3]]}")
    , ("a set must be an Array",                 failsWith "role = ArgumentOf (Primitive \"union\") 2"
                                                           "let g : Document =\n  r = union [ 1 ] 2\n")
    , ("a set cannot hold a function",           failsWith "expectedRefinement = \"Array Data\""
                                                           "let g : Document =\n  r = union [ (fn x => x) ] [ ]\n")

      -- distinct, the set operations, min and max conserve their elements' refinements, a, which
      -- is value where it is checked and never a name of the program
    , ("a built-in's variable is never the program's", compilesToJSON "let g : Document =\n  m = min [ 3 | 1 | 2 ]\n  d = distinct [ 1 | 1 | 2 ]\n  where a = 5\n"
                                                                      "{\"m\": 1, \"d\": [1, 2]}")
    , ("erased where it is checked",              failsWith "expectedRefinement = \"Array Number\""
                                                            "let g : Document =\n  m = min [ 1 | \"x\" ]\n")
    , ("its signature conserving",                withTests 1 . property $
                                                  fmap signatureResult (Map.lookup "min" builtinSignatures) === Just (R.Named (R.RDefined "a")))
    , ("a set operation needs an Array",         Lisp.failsWith "nameOfFunc = \"intersect\""
                                                           "(document g (:r (intersect)))")
    , ("subset is true when all are in the other", compilesToJSON "let g : Document =\n  a = subset [ 1 | 2 ] [ 2 | 3 | 1 ]\n  b = subset [ 1 | 4 ] [ 1 | 2 ]\n  c = subset [ ] [ 1 ]\n  d = subset [ 1 | 1 ] [ 1 ]\n"
                                                                  "{\"a\": true, \"b\": false, \"c\": true, \"d\": true}")
    , ("subset compares records by value",       compilesToJSON "let g : Document =\n  r = subset [ (a = 1) ] [ (b = 2) | (a = 1) ]\n"
                                                                "{\"r\": true}")
    , ("subset takes two Arrays",                failsWith "nameOfFunc = \"subset\""
                                                           "let g : Document =\n  r = subset [ 1 ] [ 1 ] [ 1 ]\n")
    , ("unions joins an Array of Arrays",        compilesToJSON "let g : Document =\n  a = unions [ [ 1 | 2 ] | [ 2 | 3 ] | [ 4 ] ]\n  b = unions [ ]\n"
                                                                "{\"a\": [1, 2, 3, 4], \"b\": []}")
    , ("intersections of an Array of Arrays",    compilesToJSON "let g : Document =\n  r = intersections [ [ 1 | 2 | 3 ] | [ 2 | 3 ] | [ 3 | 2 ] ]\n"
                                                                "{\"r\": [2, 3]}")
    , ("unions of computed sets",                Lisp.compilesToJSON "(document g (:r (unions (map ((:k (1)) (:k (1 2))) (get ? k)))))"
                                                                "{\"r\": [1, 2]}")
    , ("intersections of nothing is an error",   failsWith "at least one Array to intersect"
                                                           "let g : Document =\n  r = intersections [ ]\n")
    , ("unions needs an Array of Arrays",        failsWith "role = ArgumentOf (Primitive \"unions\") 1"
                                                           "let g : Document =\n  r = unions 5\n")
    , ("each must be an Array",                  failsWith "role = ArgumentOf (Primitive \"unions\") 1"
                                                           "let g : Document =\n  r = unions [ [ 1 ] | 2 ]\n")
    ]


-- A case branch can be headed by a condition, (when cond), as well as by a pattern, a
-- literal or a comparison guard. A condition must be a Boolean; true takes the branch.
conditions :: Group
conditions = Group "Case: conditions"
    [ ("when takes a branch when true",          Lisp.compilesToJSON "(document g (:r (case 1 ((when false) \"a\") ((when (eq 1 1)) \"b\") (otherwise \"c\"))))"
                                                                "{\"r\": \"b\"}")
    , ("when can use other values",              compilesToJSON "let g : Document =\n  r = 5\n        | When Strict = \"strict\"\n        | otherwise = \"lenient\"\n  where strict = true\n"
                                                                "{\"r\": \"strict\"}")
    , ("when takes and and or",                  compilesToJSON "let g : Document =\n  r = 5\n        | When (And (Gt 5 1) (Lt 5 9)) = \"in\"\n        | otherwise = \"out\"\n"
                                                                "{\"r\": \"in\"}")
    , ("when sits beside patterns and literals", Lisp.compilesToJSON "(document g (:r (case (:k 1) (2 \"two\") ((when false) \"no\") ((:k ?v) v) (otherwise \"other\"))))"
                                                                "{\"r\": 1}")
    , ("a condition must be a Boolean",          failsWith "expectedRefinement = \"Boolean\""
                                                           "let g : Document =\n  r = 5\n        | When 1 = \"a\"\n        | otherwise = \"b\"\n")
    , ("when outside a case is an error",        failsWith "when is written as the head of a case branch"
                                                           "let g : Document =\n  r = when true\n")
    , ("when can name a function",               compilesToJSON "let when x = x\nlet g : Document =\n  r = when 1\n"
                                                           "{\"r\": 1}")

      -- Comparison guards become conditions on the case's target
    , ("a guard compares a computed target",     compilesToJSON "let g : Document =\n  r = 2 + 3\n        | Gt 4 = \"big\"\n        | otherwise = \"small\"\n"
                                                                "{\"r\": \"big\"}")
    , ("a when over all stops at the first false", Lisp.compilesToJSON "(document g (:r (case 5 ((when (all ((lt 5 1) (lt 5 (get () 9))))) \"x\") (otherwise \"y\"))))"
                                                                  "{\"r\": \"y\"}")

      -- satisfies asks a property; in a branch head, of the case's target
    , ("satisfies asks a property, the value first", Lisp.compilesToJSON "(document g (:a (satisfies \"x\" #string) :b (satisfies \"x\" #number) :c (satisfies \"https://a.org/x\" #uri) :d (satisfies \"nope\" #uri)))"
                                                                "{\"a\": true, \"b\": false, \"c\": true, \"d\": false}")
    , ("satisfies keeps errors",                 Lisp.failsWith "Index"
                                                           "(document g (:r (satisfies (get () 5) #string)))")
    , ("satisfies heads a branch",               Lisp.compilesToJSON "(document g (:r (map (array #uri \"https://a.org/1\" 3 \"x\") (fn (v) (case v ((satisfies #uri) \"an identifier\") ((satisfies #number) \"a number\") (otherwise \"other\"))))))"
                                                                "{\"r\": [\"an identifier\", \"a number\", \"other\"]}")
    , ("\8872 is satisfies",                     Lisp.compilesToJSON "(document g (:r (case 3 ((\8872 #number) \"n\") (otherwise \"o\"))))"
                                                                "{\"r\": \"n\"}")
    , ("a -> step can be satisfies",             Lisp.compilesToJSON "(document g (:a (-> 3 (satisfies #number)) :b (-> \"x\" (satisfies #number))))"
                                                                "{\"a\": true, \"b\": false}")
    , ("satisfies takes a hole for the value",   Lisp.compilesToJSON "(document g (:r (filter (1 \"x\" 2) (satisfies ? #number))))"
                                                                "{\"r\": [1, 2]}")
    , ("a subject-less satisfies needs a case",  Lisp.failsWith "satisfies is now "
                                                           "(document g (:r (map (array 1) (satisfies #string))))")
    , ("a refinement on its own is misplaced",   Lisp.failsWith "A refinement on its own"
                                                           "(document g (:r (array #string)))")
    , ("satisfies can name a function",          compilesToJSON "let satisfies x = x\nlet g : Document =\n  r = satisfies 1\n"
                                                           "{\"r\": 1}")
    ]


-- A record's context is data, the ordinary key "@context": written where it is written, as JSON-LD
-- writes it, a remote context's URL, a local context record, or an array of them. The key
-- "context" is a key as any other; a vocabulary puts its own context first by a function,
-- linked_art/document.
contexts :: Group
contexts = Group "Contexts: a context is data, its key @context"
    [ ("a remote context with local terms is an array", compilesToJSON "let g : Document =\n  @context = [ \"https://linked.art/ns/v1/linked-art.json\"\n               ---\n               ex = \"https://example.org/ns/\" ]\n  a        = 1\n"
                                                                    "{\"@context\": [\"https://linked.art/ns/v1/linked-art.json\", {\"ex\": \"https://example.org/ns/\"}], \"a\": 1}")
    , ("local keywords",                            compilesToJSON "let g : Document =\n  @context =\n    @vocab    = \"https://example.org/\"\n    @language = \"en\"\n  a        = 1\n"
                                                                   "{\"@context\": {\"@vocab\": \"https://example.org/\", \"@language\": \"en\"}, \"a\": 1}")
    , ("an expanded term definition",               compilesToJSON "let g : Document =\n  @context =\n    condition =\n      @id        = \"ex:condition\"\n      @type      = \"@id\"\n      @container = [ \"@set\" ]\n  a        = 1\n"
                                                                   "{\"@context\": {\"condition\": {\"@id\": \"ex:condition\", \"@type\": \"@id\", \"@container\": [\"@set\"]}}, \"a\": 1}")
    , ("Ouro has no null, so no context clears another", Lisp.failsWith "Ouro has no null"
                                                              "(document g (:@context null :a 1))")
    , ("nor sets a keyword to null",                Lisp.failsWith "Ouro has no null"
                                                              "(document g (:@context (:@vocab null) :a 1))")
    , ("nor maps a term to it",                     Lisp.failsWith "Ouro has no null"
                                                              "(document g (:@context (:ex null) :a 1))")
    , ("a record can be only a context",            compilesToJSON "let g : Document =\n  r =\n    @context = \"https://a.org/c.json\"\n"
                                                                   "{\"r\": {\"@context\": \"https://a.org/c.json\"}}")
    , ("a context can be computed",                 compilesToJSON "let linked_art = \"https://linked.art/ns/v1/linked-art.json\"\nlet g : Document =\n  @context = [ linked_art\n               ---\n               ex = \"https://e.org/\" ]\n  a        = 1\n"
                                                                   "{\"@context\": [\"https://linked.art/ns/v1/linked-art.json\", {\"ex\": \"https://e.org/\"}], \"a\": 1}")
    , ("any key can be a keyword",                  compilesToJSON "let g : Document =\n  @id = \"https://a.org/1\"\n  a   = 1\n"
                                                                   "{\"@id\": \"https://a.org/1\", \"a\": 1}")

    -- A context is a pair as any other: where it is written, and the key context is no context
    , ("a context written last is written last",   compilesToJSON "let g : Document =\n  a        = 1\n  b        = 2\n  @context = \"https://a.org/c.json\"\n"
                                                                   "{\"a\": 1, \"b\": 2, \"@context\": \"https://a.org/c.json\"}")
    , ("context is a key as any other",             compilesToJSON "let g : Document =\n  context = \"https://a.org/c.json\"\n  a       = 1\n"
                                                                   "{\"context\": \"https://a.org/c.json\", \"a\": 1}")
    , ("two contexts are a key written twice",      failsWith "The key '@context' is written twice"
                                                              "let g : Document =\n  @context = \"https://x.org/c.json\"\n  @context = \"https://y.org/c.json\"\n  a        = 1\n")

    -- An inlay's context is an attribute pair as any other: kept, in its place, unless the record
    -- writes its own, which wins
    , ("an inlay keeps its record's context",       compilesToJSON (ctx <> "let g : Document =\n  r =\n    include c\n    b = 2\n")
                                                                   "{\"r\": {\"@context\": \"https://a.org/c.json\", \"a\": 1, \"b\": 2}}")
    , ("a written context wins over it",            compilesToJSON (ctx <> "let g : Document =\n  r =\n    include c\n    @context = \"https://w.org/c.json\"\n    b        = 2\n")
                                                                   "{\"r\": {\"a\": 1, \"@context\": \"https://w.org/c.json\", \"b\": 2}}")
    , ("a pipeline keeps its context",              compilesToJSON (ctx <> "let g : Document =\n  r =\n    include c\n    b = 2\n    x = 3\n")
                                                                   "{\"r\": {\"@context\": \"https://a.org/c.json\", \"a\": 1, \"b\": 2, \"x\": 3}}")
    , ("a context array is written as it is",       compilesToJSON "let g : Document =\n  @context = [ \"https://a.org/c.json\" | \"https://a.org/c.json\" ]\n  a        = 1\n"
                                                                   "{\"@context\": [\"https://a.org/c.json\", \"https://a.org/c.json\"], \"a\": 1}")
    , ("its entries in their order",                compilesToJSON "let g : Document =\n  @context = [ \"https://a.org/c.json\"\n               ---\n               ex = \"https://e.org/\"\n               ---\n               \"https://a.org/c.json\" ]\n  a        = 1\n"
                                                                   "{\"@context\": [\"https://a.org/c.json\", {\"ex\": \"https://e.org/\"}, \"https://a.org/c.json\"], \"a\": 1}")
    , ("validate keeps a repeat",                   withTests 1 . property $
                                                       fmap (T.filter (/= ' ') . T.filter (/= '\n') . TL.toStrict)
                                                            (validate "t.json" "{\"@context\": [\"https://a.org/c.json\", \"https://a.org/c.json\"], \"a\": 1}" defaultOptions)
                                                       === Right "{\"@context\":[\"https://a.org/c.json\",\"https://a.org/c.json\"],\"a\":1}")

    , ("validate keeps a context array",            withTests 1 . property $
                                                       fmap (T.filter (/= ' ') . T.filter (/= '\n') . TL.toStrict)
                                                            (validate "t.json" "{\"@context\": [\"https://a.org/c.json\", {\"ex\": \"https://e.org/\"}], \"a\": 1}" defaultOptions)
                                                       === Right "{\"@context\":[\"https://a.org/c.json\",{\"ex\":\"https://e.org/\"}],\"a\":1}")

    -- A context is not read as JSON-LD: the compiler knows no vocabulary, and a context's shape is
    -- for a vocabulary's own functions and refinements to check, so any value is written as it is
    , ("a context is not checked",                  compilesToJSON "let g : Document =\n  @context =\n    ex = 5\n  a        = 1\n"
                                                                   "{\"@context\": {\"ex\": 5}, \"a\": 1}")
    , ("nor is a remote one's URL",                 compilesToJSON "let g : Document =\n  @context = \"not a url\"\n  a        = 1\n"
                                                                   "{\"@context\": \"not a url\", \"a\": 1}")
    ]
    where
    ctx = "let c =\n  @context = \"https://a.org/c.json\"\n  a        = 1\n"


-- A special form's name is bound like any other name, as in Scheme: a binding around a form,
-- whether an attribute key, a let binding, a parameter or a define/procedure, shadows it, and the form is
-- then an ordinary call of the binding. The forms Canon writes are not the source's, so no
-- binding can capture them.
specialFormsAreBindings :: Group
specialFormsAreBindings = Group "Special forms are bindings, as in Scheme"
    [ ("a let binding shadows a special form",      Lisp.compilesToJSON "(document g (let ($array (fn (x) (+ x 1))) (:r (array 1))))"
                                                                   "{\"r\": 2}")
    , ("as does a bound map, which is called",      compilesToJSON "let g : Document =\n  r = map 1\n  where map = fn x => x\n"
                                                                   "{\"r\": 1}")
    , ("a parameter, even one named fn",            Lisp.compilesToJSON "(define/procedure call (fn) (fn)) (document g (:r (call (fn () 1))))"
                                                                   "{\"r\": 1}")
    , ("a defn, throughout its module",             Lisp.compilesToJSON "(define/procedure array (x) (+ x 1)) (document g (:r (array 1)))"
                                                                   "{\"r\": 2}")
    , ("with a warning, as for a built-in",         warnsWith "or a special form replaces it throughout the file"
                                                              "let array x = x + 1\nlet g : Document =\n  r = [ 1 ]\n")
    , ("and its calls have its arity",              Lisp.failsWith "IncorrectArity"
                                                              "(define/procedure array (x) x) (define/procedure h () (array 1 2)) (document g (:r 1))")
    , ("a binding, whose value is no function",     failsWith "'image' is also a special form, which a binding of the same name shadows"
                                                              "let g : Document =\n  r = image \"a\" 1\n  where image = \"x\"\n")
    , ("only where the binding is",                 compilesToJSON "let g : Document =\n  a = array\n      where array = 1\n  b = [ 1 | 2 ]\n"
                                                                   "{\"a\": 1, \"b\": [1, 2]}")
    , ("an inlay is shadowed too",                  compilesToJSON "let g : Document =\n  r = [ inlay 1 | 2 ]\n  where inlay = fn x => x\n"
                                                                   "{\"r\": [1, 2]}")
    , ("Canon's forms are not captured",            Lisp.compilesToJSON "(document g (let ($case 1 $fn 2 $inlay 3) (:r (or false true) :s (map (1 2) (+ ? 1)) :t (with (:a 1) :b 2))))"
                                                                   "{\"r\": true, \"s\": [2, 3], \"t\": {\"a\": 1, \"b\": 2}}")
    , ("nor is a guard's",                          Lisp.compilesToJSON "(document g (let ($let 4) (:r (case 5 ((lt 3) \"small\") (otherwise \"big\")))))"
                                                                   "{\"r\": \"big\"}")
    ]


-- Known gaps, numbered as in the specification's Appendix B. Each test pins the current,
-- incorrect behaviour; the change that fixes a gap adds a test of the correct behaviour and
-- keeps the pin, run negated (fixedGap), so the old behaviour coming back fails the suite.
knownGaps :: Group
knownGaps = Group "Known gaps: current and fixed"
    [ ("gap 9 (fixed): no suggestion for a local name", fixedGap $ failsWithout "Perhaps you meant"
                                                                 "let g : Document =\n  r = artst\n  where artist = 1\n")
    , ("gap 10 (fixed): get's missing-key hint mentions define", fixedGap $ failsWith "'define'"
                                                              "let g : Document =\n  r = get p b\n  where p = (a = 1)\n")
    , ("gap 10 (fixed): subtraction's hint names L.Duration", fixedGap $ failsWith "L.Duration"
                                                              "let g : Document =\n  r = \"a\" - 1\n")
    , ("gap 10 (fixed): a reserved $ name is called an attribute key", fixedGap $ failsWith "for your attribute"
                                                              "let g : Document =\n  r = get\n  where get = 1\n")
    , ("gap 11 (fixed): a parameter named fn",      fixedGap $ Lisp.failsWith "A fn is written"
                                                              "(define/procedure call (fn) (fn)) (document g (:r (call 1)))")
    , ("gap 14 (fixed): a record of only inlays is made", Lisp.compilesToJSON "(define/procedure a () (:k 1)) (define/procedure b () (:j 2)) (document g (make record (inlay (a)) (inlay (b))))"
                                                              "{\"k\": 1, \"j\": 2}")
    , ("gap 17 (fixed): a URI's empty root path is dropped", fixedGap $ compilesToJSON "let g : Document =\n  u = \"https://a.org/\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org\"}")
    , ("gap 18 (fixed): an attribute pair among values has no hint", fixedGap $ Lisp.failsWithout "(1 (:a 2))"
                                                                 "(document g (:r (1 :a 2)))")
    , ("gap 21 (fixed): validate rejects a \\u escape", fixedGap . withTests 1 . property $
                                                    assert (either (const True) (const False)
                                                                   (validate "t.json" "{\"k\": \"\\u00e9\"}" defaultOptions)))
    , ("gap 21 (fixed): and an escaped slash",    fixedGap . withTests 1 . property $
                                                    assert (either (const True) (const False)
                                                                   (validate "t.json" "{\"k\": \"\\/\"}" defaultOptions)))
    , ("gap 21 (fixed): but accepts a Haskell escape", fixedGap . withTests 1 . property $
                                                    fmap (T.isInfixOf "\"k\": \"A\"" . TL.toStrict)
                                                         (validate "t.json" "{\"k\": \"\\x41\"}" defaultOptions)
                                                    === Right True)
    , ("gap 22 (fixed): a URI's empty path segment is dropped", fixedGap $ compilesToJSON "let g : Document =\n  u = \"https://a.org/x//y\" :: Uri\n"
                                                                      "{\"u\": \"https://a.org/x/y\"}")
    , ("gap 22 (fixed): so is a leading one",      fixedGap $ compilesToJSON "let g : Document =\n  u = \"https://a.org//x\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org/x\"}")
    , ("gap 23 (fixed): an unterminated string is reported where the input ends", fixedGap $ Lisp.importsFailAt "SYN0000" ("inline-test", 1, 21) ["Malformed or unrecognized lexical token sequence"] []
                                                                                "(document g (:r \"open))")
    , ("gap 24 (fixed): #date accepts a year of fewer than four digits", fixedGap $ compilesToJSON "let g : Document =\n  d = \"81-01-01T00:00:00Z\" :: Date\n"
                                                                                "{\"d\": \"81-01-01T00:00:00Z\"}")
    , ("gap 25: warning codes collide across categories", withTests 1 . property $
                                                    map smartWarningCode [ Lint (UnanchoredLiteral "a" "b")
                                                                         , Semantic (ElidedPropertyAssign "k" "define")
                                                                         , Vocab (UnboundTypeReference "T" "r") ]
                                                    === ["WRN0000", "WRN0000", "WRN0000"])
    , ("gap 26: an unknown export is a lexical error", importsFailAt "SYN0000" ("inline-test", 1, 8) ["The module exports 'f', but defines no function by that name"] []
                                                                    "export f\nlet g : Document =\n  r = 1\n")
    , ("gap 31: a key cannot hold a '.'",            Lisp.importsFailAt "SYN0000" ("inline-test", 1, 19) ["Unexpected token: '.'"] []
                                                                     "(document g (:ex:a.b 1 :y 2))")
    , ("gap 31: a '/' ends a key",                   Lisp.importsFailAt "SCP0000" ("inline-test", 1, 19) ["variableName = \"/b\""] []
                                                                     "(document g (:ex:a/b 1 :y 2))")
    , ("gap 31: a '#' ends a key",                   compilesToJSON
                                                                     "let g : Document =\n  ex:a = 1 :: B\n  y    = 2\n"
                                                                     "{\"ex:a\": 1, \"y\": 2}")
    , ("gap 39 (fixed): insert floors a fractional index", fixedGap $ compilesToJSON "let g : Document =\n  r = insert [ 1 | 2 ] 1.5 \"x\"\n"
                                                                   "{\"r\": [1, \"x\", 2]}")
    , ("gap 41 (fixed): WRN0000 says a value is erased", fixedGap $ warnsWith "will be completely erased"
                                                               "let g : Document =\n  r = [ (empty :: Record) | \"x\" ]\n")
    , ("a string after (make record) is kept, without a warning", compilesWithoutWarnings "let g : Document =\n  r = [ empty :: Record | \"x\" ]\n")
    , ("and is the array's second value",            compilesToJSON "let g : Document =\n  r = [ empty :: Record | \"x\" ]\n"
                                                                   "{\"r\": [{}, \"x\"]}")
    , ("gap 42 (fixed): a removed form's name is reserved as a key", fixedGap $ failsWith "ShadowedVariableError"
                                                                   "let g : Document =\n  a =\n    attr = 1\n")
    , ("gap 42 (fixed): and as a binding",           fixedGap $ failsWith "ShadowedVariableError"
                                                              "let g : Document =\n  r = defun\n  where defun = 1\n")
    , ("gap 43: a binding may be named map",         compilesToJSON "let g : Document =\n  r = map\n  where map = 1\n"
                                                                   "{\"r\": 1}")
    , ("gap 43: and a key",                          compilesToJSON "let g : Document =\n  map = 1\n"
                                                                   "{\"map\": 1}")
    , ("gap 43 (fixed): but not list",               fixedGap $ failsWith "ShadowedVariableError"
                                                              "let g : Document =\n  r = list\n  where list = 1\n")
    , ("gap 43 (fixed): and a bound map is not called", fixedGap $ failsWith "LexicalError"
                                                              "let g : Document =\n  r = map 1\n  where map = fn x => x\n")
    , ("gap 44 (fixed for names): an uncalled function's unbound name", fixedGap $ compilesToJSON "let f = nope\nlet g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("gap 44 (fixed for arity): and its wrong arity", fixedGap $ compilesToJSON "let f x = x\nlet h = f 1 2\nlet g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("gap 44 (fixed for names): an untaken branch's unbound name", fixedGap $ compilesToJSON "let g : Document =\n  r = 1\n        | Eq 1 = \"a\"\n        | otherwise = nope\n"
                                                                   "{\"r\": \"a\"}")
    , ("gap 44 (fixed): an uncalled function's recursion", fixedGap $ compilesToJSON "let f = f\nlet g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("gap 45: a binding of and is ignored at a call", Lisp.compilesToJSON "(document g (let ($and (fn (a b) 1)) (:r (and true false))))"
                                                                   "{\"r\": false}")
    , ("gap 45: and of with",                        Lisp.compilesToJSON "(document g (let ($with (fn (a b) 1)) (:r (with (:a 1) :b 2))))"
                                                                   "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("gap 46 (fixed): an unknown top-level form is named by its Haskell constructor", fixedGap $ importsFailAt "SYN0000" ("inline-test", 1, 2) ["Invalid top-level keyword: Symbol"] []
                                                                   "(foo f () 1)\n(document g (:r 1))")
    , ("an unknown top-level form is named as written", Lisp.importsFailAt "SYN0000" ("inline-test", 1, 2) ["'foo' cannot begin a form at the top level", "A file's top level holds"] []
                                                                   "(foo f () 1)\n(document g (:r 1))")
    , ("and a top level that is not a form",       Lisp.importsFailAt "SYN0000" ("inline-test", 1, 1) ["A top-level form begins with '(', not ':k'"] []
                                                                   ":k (document g (:r 1))")
    , ("gap 47 (fixed): a name that begins with null is read as null and a name", fixedGap $ failsWith "Expected a function name"
                                                                   "let null_result x = x\nlet g : Document =\n  r = null_result 1\n")
    , ("gap 47 (fixed): and one that begins with true", fixedGap $ failsWith "Expected a function name"
                                                                   "let truer x = x\nlet g : Document =\n  r = truer 1\n")
    , ("gap 47 (fixed): and a graph named so",      fixedGap $ failsWith "Expected graph name"
                                                                   "let null_results : Document =\n  r = 1\n")
    , ("gap 47 (fixed): and an attribute named so, read where it is used", fixedGap $ failsWith "a value without a key"
                                                                   "let g : Document =\n  null-ish = 1\n  r        = null_ish\n")
    , ("gap 48 (fixed): a whole number of ten million or more is written in scientific notation", fixedGap $ compilesToJSON "let g : Document =\n  a = 9999999\n  b = 10000000\n  c = 123456789\n"
                                                                   "{\"a\": 9999999, \"b\": 1.0e7, \"c\": 1.23456789e8}")
    , ("gap 48 (fixed): and so is a small fraction", fixedGap $ compilesToJSON "let g : Document =\n  r = 0.00001\n"
                                                                   "{\"r\": 1.0e-5}")
    , ("gap 49 (fixed): a define/constant in an expression is an unknown qualifier define", fixedGap $ Lisp.failsWith "qualifierName = \"define\""
                                                                   "(document g (:r (define/constant q 1)))")
    , ("gap 49 (fixed): not the error a local definition is", fixedGap $ Lisp.failsWithout "can only appear at the top level of a file"
                                                                   "(document g (:r (define/constant q 1)))")
    , ("gap 49 (fixed): a define/constant in an expression is a local definition", Lisp.failsWith "A definition can only appear at the top level of a file."
                                                                   "(document g (:r (define/constant q 1)))")
    , ("gap 49 (fixed): and so is a define/refinement", Lisp.failsWith "A definition can only appear at the top level of a file."
                                                                   "(document g (:r (define/refinement p (#record r) true)))")
    , ("gap 50 (fixed): satisfies is false when an assertion inside the refinement fails", fixedGap $ compilesToJSON "refinement Labelled =\n  <r ∈ Record : (get r label :: Text) == \"x\">\nlet g : Document =\n  r = satisfies (label = 1) (?%subject :: Labelled)\n"
                                                                   "{\"r\": false}")
    , ("gap 51: decimal arithmetic is binary floating point", compilesToJSON "let g : Document =\n  a = 0.1 + 0.2\n  b = 3 * 1.1\n  c = fold [ 3.72 | 3.36 | 3.4 ] 0 (+)\n"
                                                                   "{\"a\": 0.30000000000000004, \"b\": 3.3000000000000003, \"c\": 10.48}")
    , ("gap 53 (fixed): a #date before the year 1000 loses its leading zeros", fixedGap $ compilesToJSON "let g : Document =\n  d = \"0079-08-24T12:00:00Z\" :: Date\n"
                                                                   "{\"d\": \"79-08-24T12:00:00Z\"}")
    , ("gap 54 (fixed): validate keeps a timespan's date that is not one", fixedGap . withTests 1 . property $
                                                    fmap (T.isInfixOf "\"begin_of_the_begin\": \"hello\"" . TL.toStrict)
                                                         (validate "t.json" "{\"timespan\": {\"begin_of_the_begin\": \"hello\"}}" defaultOptions)
                                                    === Right True)
    , ("gap 55 (fixed): array is unbound",          fixedGap $ importsFailAt "SCP0000" ("inline-test", 1, 15) ["array"] []
                                                                   "let g : Document =\n  r = [ 1 | 2 ]\n")
    , ("gap 57 (fixed): a misplaced (∈ p) is an unbound %in", fixedGap $ importsFailAt "SCP0000" ("inline-test", 1, 17) ["%in"] []
                                                                   "let g : Document =\n  a = in number\n")
    , ("gap 59 (fixed): an array that fails a refinement is 'a array'", fixedGap $ failsWith "a array that is not non-empty"
                                                                   "refinement Non-Empty =\n  doc \"d\"\n  <xs ∈ Array : len xs > 0>\nlet g : Document =\n  a = [ ] :: Non-Empty\n")
    , ("gap 60 (fixed): a type mismatch lists eight built-in refinements", fixedGap $ failsWith "built-in refinements are string, number, boolean, uri, date, record, array and function."
                                                                   "let g : Document =\n  r = [ (fn n => n) | \"x\" ]\n")
    , ("gap 62 (fixed): an error inside an array is a second error at its check", fixedGap $ failsWith "given = \"an array whose element 1 is an error\""
                                                                   "let total (xs : Array Number) : Number = fold xs 0 (+)\nlet g : Document =\n  xs = [ \"a\" :: Number ]\n  r  = total xs\n")
    , ("gap 61 (fixed): a function at a key is reported at its document", fixedGap $ importsFailAt "TYP0000" ("inline-test", 1, 1) ["is a function, not data"] []
                                                                   "let g : Document =\n  f = (+)\n")
    , ("gap 60 (fixed): and a function in the output is 'not a value'", fixedGap $ failsWith "is a function, not a value"
                                                                   "let g : Document =\n  f = (+)\n")
    , ("gap 63 (fixed): a unit of an infinite amount is a duration of 309 digits", fixedGap $ compilesToJSON "let g : Document =\n  r = days (100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.0 * 10)\n"
                                                                   ("{\"r\": \"P17976931348623160" <> T.replicate 292 "0" <> "D\"}"))
    , ("gap 64: a unit of a negative amount is no duration",  Lisp.compilesToJSON "(document g (:r (days -2)))"
                                                                   "{\"r\": \"-P2D\"}")
    , ("gap 65 (fixed): arrays holding a function are never equal", fixedGap $ compilesToJSON "let g : Document =\n  r = xs == xs\n  where xs = map [ 1 ] (fn x => not)\n"
                                                                   "{\"r\": false}")
    , ("gap 65 (fixed): eq takes data, so an array holding a function is outside its domain", failsWith "expectedRefinement = \"Data\""
                                                                   "let g : Document =\n  r = xs == xs\n  where xs = map [ 1 ] (fn x => not)\n")
    , ("gap 66 (fixed): a date shifted before the year 0 is no date", fixedGap $ compilesToJSON "let g : Document =\n  r = shift/backward \"0001-01-01T00:00:00Z\" (years 2)\n"
                                                                   "{\"r\": \"-0001-01-01T00:00:00Z\"}")
    , ("gap 68 (fixed): a name heading a case branch is an inexhaustive case", fixedGap $ failsWith "Guard condition operator missing from internal builtin registry"
                                                                   "let g : Document =\n  r = 20\n        | Number = \"a number\"\n        | otherwise = \"other\"\n")
    , ("gap 67 (fixed): a refinement recursive through its subject's type is refused", fixedGap $ failsWith "'name-tree' calls itself"
                                                                   "refinement Name-Tree =\n  doc \"A Name, whose parts are Names.\"\n  <n ∈ Record type -> \"Name\" content -> Text .. ∪ Record type -> \"Name\" part -> (Array Name-Tree) .. : true>\nlet g : Document =\n  r = (type = \"Name\" part = [ (type = \"Name\"; content = \"Manet\") ]) :: Name-Tree\n")
    , ("gap 70 (fixed): a malformed type's hint writes record types and text by their old names", fixedGap $ Lisp.failsWith "(record :label string)"
                                                                   "(define/refinement p <m ⊢ (∪ 1)> (doc \"d\")) (document g (:r 1))")
    , ("gap 70 (fixed): and so does an assertion's",               fixedGap $ failsWith "x string), or"
                                                                   "let g : Document =\n  r = 1 :: (union 1)\n")
    , ("gap 69 (fixed): a body asking its subject of itself is offered as a type naming the subject", fixedGap $ warnsWith "Refinement ∖ R"
                                                                   "refinement Russell =\n  doc \"The refinements not in themselves.\"\n  <r ∈ Refinement : not (r ∈ R)>\nlet g : Document =\n  r = 1\n")
    , ("gap 72: a record holding a function is asked as a record and as data", fixedGap $ compilesToJSON "let ops (n : Number) =\n  inc = fn x => x + n\nlet g : Document =\n  a = ops 2 ∈ Record\n  b = ops 2 ∈ Data\n"
                                                                   "{\"a\": true, \"b\": true}")
    , ("gap 72: asked as data, it is not, data being checked through", compilesToJSON "let ops (n : Number) =\n  inc = fn x => x + n\nlet g : Document =\n  a = ops 2 ∈ Record\n  b = ops 2 ∈ Data\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("gap 72 (fixed): though asserted a record, it is refused",   fixedGap $ failsWith "a procedure"
                                                                   "let ops (n : Number) =\n  inc = fn x => x + n\nlet f (r : Record) = 1\nlet g : Document =\n  a = f (ops 2)\n")
    , ("gap 73 (fixed): a parameter's type, named nothing by its caller, finds no parameter before it", fixedGap $ failsWith "is a value written"
                                                                   (later <> "let g : Document =\n  a = later 1 5\n"))
    , ("gap 73 (fixed): it reads the caller's name in its place, refusing what holds", fixedGap $ failsWith "expectedRefinement = \"Gt "
                                                                   (later <> "let g : Document =\n  a = later 1 5\n  where n = 100\n"))
    , ("gap 73 (fixed): and taking what does not",                  fixedGap $ compilesToJSON
                                                                   (later <> "let g : Document =\n  a = later 9 5\n  where n = 0\n") "{\"a\": 5}")
    , ("gap 74 (fixed): an earlier argument refused is refused",    failsWith "expectedRefinement = \"Number\""
                                                                   (later <> "let g : Document =\n  a = later \"x\" 5\n"))
    , ("gap 76 (fixed): a constant in a signature's type reads the caller's name in its place", fixedGap $ failsWith "expectedRefinement = \"Gt 100\""
                                                                   (cutoff <> "let g : Document =\n  a = f 50\n  where cutoff = 100\n"))
    , ("gap 76 (fixed): and a type variable the caller's value of its name", fixedGap $ failsWith "expectedRefinement = \"1\""
                                                                   "let f (x : A) : A =\n  doc \"d\"\n  x\nlet g : Document =\n  a = f 1\n  b = f \"s\"\n")
    , ("gap 76 (fixed): a signature's constant is its own",         compilesToJSON (cutoff <> "let g : Document =\n  a = f 50\n  where cutoff = 100\n")
                                                                   "{\"a\": 50}")
    , ("gap 76 (fixed): and its variable a variable, beside any key", compilesToJSON "let f (x : A) : A =\n  doc \"d\"\n  x\nlet g : Document =\n  a = f 1\n  b = f \"s\"\n"
                                                                   "{\"a\": 1, \"b\": \"s\"}")
    , ("gap 75 (fixed): a function named where a relation takes a value is no value written", failsWith "is a value written"
                                                                   (half <> "let f (n : Gt Half) =\n  doc \"d\"\n  n\nlet g : Document =\n  a = 1\n"))
    , ("gap 75 (fixed): and again, as no refinement",               fixedGap $ failsWith "'Half' is a function, not a refinement"
                                                                   (half <> "let f (n : Gt Half) =\n  doc \"d\"\n  n\nlet g : Document =\n  a = 1\n"))
    , ("gap 74 (fixed): and again, as no value, in the type that names it", fixedGap $ failsWith "is a value written"
                                                                   (later <> "let g : Document =\n  a = later \"x\" 5\n"))
    , ("gap 78: a value named in a relation's argument is written as a type's name", warnsWith "The type Gt Limit ∩ Text holds no value"
                                                                   "let limit = 3\nlet f (x : Gt Limit ∩ Text) =\n  doc \"d\"\n  x\nlet g : Document =\n  a = 1\n")
    , ("gap 77 (fixed): a case given as an argument is judged against the function's result", fixedGap $ warnsWith "This branch gives 2, outside Text"
                                                                   "let label (x : Number) : Text =\n  to_string (x | 1 = 2 | otherwise = 3)\nlet g : Document =\n  a = label 1\n")
    ]
    where
    later = "let later (n : Number) (m : Gt N) : Number =\n  doc \"d\"\n  m\n"
    half  = "let half (x : Number) =\n  doc \"d\"\n  x\n"
    cutoff = "let cutoff = 10\nlet f (x : Gt Cutoff) =\n  doc \"d\"\n  x\n"
