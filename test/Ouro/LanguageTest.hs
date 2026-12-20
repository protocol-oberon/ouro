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
import           Utils                     (compilesToJSON,
                                            compilesWithoutWarnings, emitsExactly,
                                            failsWith, failsWithout, fixedGap, fixture,
                                            importsFailAt, readSourceFile, shouldCompileTo,
                                            warnsWith)


-- Only attribute pairs and elements reach the output. Functions, built-ins and other
-- compile-time values must be used up before then, or the graph does not compile.
serialisation :: Group
serialisation = Group "Serialisation: only values reach the output"
    [ -- A Number is written as JavaScript writes it: whole, or in plain decimal, between 10^-7 and 10^21
      ("a whole number is written whole",           compilesToJSON "let g : Document =\n  a = 9999999\n  b = 10000000\n  c = 123456789\n  d = 0 - 42\n"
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
    , ("in an array too",                           importsFailAt "TYP0000" ("inline-test", 2, 7) ["expectedType = \"data\""] []
                                                              "let g : Document =\n  f = [ 1 | 2 | (+) ]\n")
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
    , ("a built-in has no names to show",           failsWith "Perhaps call it with its arguments."
                                                              "let g : Document =\n  r = [ to_string ]\n")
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
    , ("+ adds two numbers",                         failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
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
    [ ("insert counts negative indexes from the end", compilesToJSON "let g : Document =\n  r = insert [ 1 | 2 | 3 ] (0 - 1) 4\n"
                                                                   "{\"r\": [1, 2, 4, 3]}")
    , ("nth is replaced by get",                    failsWith "has been replaced by get"
                                                              "let g : Document =\n  r = nth 0 [ 1 | 2 ]\n")
    , ("get walks a path of keys",                  compilesToJSON "let g : Document =\n  p = p\n  v = get p q r\n  where p = (q = (r = 5))\n"
                                                                   "{\"p\": {\"q\": {\"r\": 5}}, \"v\": 5}")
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
    , ("array/length counts an array's elements",   compilesToJSON "import std/array\nlet g : Document =\n  a = array/length [ 1 | [ 2 | 3 ] | (k = 4) ]\n  b = array/length [ ]\n"
                                                                   "{\"a\": 3, \"b\": 0}")
    , ("and text/length a text's characters",       compilesToJSON "import std/text\nlet g : Document =\n  a = text/length \"Amsterdam\"\n  b = text/length \"Málaga\"\n  c = text/length \"\"\n"
                                                                   "{\"a\": 9, \"b\": 6, \"c\": 0}")
    , ("a record's length is a type error",         failsWith "role = ArgumentOf (Primitive \"text/length\") 1"
                                                              "import std/text\nlet g : Document =\n  r = text/length (a = 1)\n")
    , ("a URI is its text, so its length counts it", compilesToJSON "import std/text\nlet g : Document =\n  r = text/length (\"https://a.org/x\" :: Uri)\n"
                                                                   "{\"r\": 15}")
    , ("a length takes one argument",               failsWith "IncorrectArity"
                                                              "import std/array\nlet g : Document =\n  r = array/length [ 1 ] [ 2 ]\n")
    , ("a length is an ordinary function value",    compilesToJSON "import std/text\nlet g : Document =\n  r = map [ \"ab\" | \"cde\" ] text/length\n"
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

    -- (attr key value) was removed: an attribute pair is written ':key value', and a key is
    -- never computed. This also removed gap 5, a computed key dropped inside a record.
    , ("attr is removed",                           failsWith "attr has been removed"
                                                              "let g : Document =\n  r = attr \"k\" 1\n")
    , ("and inside an array",                       failsWith "attr has been removed"
                                                              "let g : Document =\n  r = [ attr \"k\" 1 ]\n")

    -- (and a b) is true when both operands are, and (or a b) when one is; (all array) and
    -- (any array) are the n-ary and and or. Each stops at the operand that decides it, and
    -- checks every operand it reaches as a #boolean
    , ("and is true when both operands are",        compilesToJSON "let g : Document =\n  a = true and true\n  b = true and false\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("or is true when one operand is",            compilesToJSON "let g : Document =\n  a = false or true\n  b = false or false\n"
                                                                   "{\"a\": true, \"b\": false}")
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
    , ("an Array given another way is read whole",  compilesToJSON "let g : Document =\n  a = all conds\n  b = any conds\n  c = any (map [ 1 | 2 ] (fn n => n > 1))\n  where conds = [ true | false ]\n"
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
    , ("and and or guard an index",                 compilesToJSON "import std/array\nlet g : Document =\n  featured = array/length tags > 0 and get tags 0 == \"featured\"\n  listed   = array/length tags == 0 or get tags 0 == \"listed\"\n  where tags = [ ]\n"
                                                                   "{\"featured\": false, \"listed\": true}")
    , ("a chain of comparisons is all over its pairs", compilesToJSON "let g : Document =\n  r = all [ 2 < 1 | 1 < get [ ] 5 ]\n"
                                                                       "{\"r\": false}")

      -- (fold array init f): a left fold, f called on the running value and each element
    , ("fold reduces an Array from a start",        compilesToJSON "let g : Document =\n  a = fold [ 1 | 2 | 3 ] 0 (+)\n  b = fold [ 2 | 3 | 4 ] 1 ( * )\n  c = fold [ ] 7 (+)\n"
                                                                   "{\"a\": 6, \"b\": 24, \"c\": 7}")
    , ("it goes from the left",                     compilesToJSON "let g : Document =\n  r = fold [ 1 | 2 | 3 ] 10 (-)\n"
                                                                   "{\"r\": 4}")
    , ("its function takes the running value first", compilesToJSON "let g : Document =\n  r = fold [ \"a\" | \"b\" ] \"\" (fn s x => s ++ x)\n"
                                                                     "{\"r\": \"ab\"}")
    , ("it builds a record",                        compilesToJSON "import std/record\nlet g : Document =\n  r = fold [ 1 | 2 ] (type = \"Set\") (fn set n => record/adjoin set (member = n))\n"
                                                                   "{\"r\": {\"type\": \"Set\", \"member\": [1, 2]}}")
    , ("it is a threading step",                    compilesToJSON "let g : Document =\n  r = [ 1 | 2 | 3 ] |> map (fn n => n * 2) |> fold 0 (+)\n"
                                                                   "{\"r\": 12}")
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
    , ("a returned fn is called through where",     compilesToJSON "let greet who = fn greeting => greeting ++ \", \" ++ who\nlet g : Document =\n  r = f \"hello\"\n  where f = greet \"Manet\"\n"
                                                                   "{\"r\": \"hello, Manet\"}")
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
    , ("which a document does not write",           importsFailAt "TYP0000" ("inline-test", 8, 7) ["expectedType = \"data\""] []
                                                              (handle <> "let g : Document =\n  a = ops 2\n"))
    , ("an array holds one too",                    compilesToJSON "let g : Document =\n  a = fs ∈ Array\n  b = fs ∈ Data\n  where fs = [ 1 | not ]\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("a value holding an error is that error, asked", failsWithout "\"a\": true"
                                                                 "let g : Document =\n  a = (k = \"x\" + 1) ∈ Record\n")
    ]
    where
    handle = "let ops (n : Number) =\n  doc \"d\"\n  inc = fn x => x + n\n"
          <> "let apply_inc (r : Record inc -> ?f ..) (x : Number) =\n  doc \"d\"\n  f x\n"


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

      -- A compact IRI is one key
    , ("a compact IRI is one key",                  compilesToJSON "let g : Document =\n  crm:P2_has_type = \"x\"\n  y               = 2\n"
                                                                   "{\"crm:P2_has_type\": \"x\", \"y\": 2}")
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
      -- A property defined in Ouro is read by its whole name, qualified or not; one the module does not define is unknown, at its tag
    , ("a refinement the module does not define is unknown", importsFailAt "SYN0000" ("inline-test", 2, 25) ["Unknown refinement: Titled"] []
                                                                     "let g : Document =\n  r = (_label = \"A\") :: Titled\n")
    , ("an imported one is read through its import", importsFailAt "SCP0007" ("inline-test", 2, 25) ["This file imports nothing"] []
                                                                     "let g : Document =\n  r = (_label = \"A\") :: people/Titled\n")
      -- Arrays
    , ("an array may mix types",                    compilesToJSON "let g : Document =\n  r = [ 1 | \"a\" | true ]\n"
                                                                   "{\"r\": [1, \"a\", true]}")
    , ("array/join joins any two arrays",           compilesToJSON "import std/array\nlet g : Document =\n  r = array/join [ 1 | \"a\" ] [ 2 | 3 ]\n  s = array/join [ 1 | 2 ] [ \"a\" ]\n"
                                                                   "{\"r\": [1, \"a\", 2, 3], \"s\": [1, 2, \"a\"]}")
    , ("and empty ones",                            compilesToJSON "import std/array\nlet g : Document =\n  r = array/join [ ] [ 1 ]\n  s = array/join [ ] [ ]\n"
                                                                   "{\"r\": [1], \"s\": []}")
    , ("insert takes any value into an array",      compilesToJSON "let g : Document =\n  r = insert [ 1 | 2 ] 0 \"x\"\n  s = insert [ ] 0 1\n"
                                                                   "{\"r\": [\"x\", 1, 2], \"s\": [1]}")
    , ("insert's index is an integer",              importsFailAt "TYP0002" ("inline-test", 2, 24) ["expectedRefinement = \"Integer\"", "1.5"] []
                                                                   "let g : Document =\n  r = insert [ 1 | 2 ] 1.5 \"x\"\n")
    , ("and so is replace-at's",                    failsWith "expectedRefinement = \"Integer\""
                                                                   "let g : Document =\n  r = replace_at [ 1 | 2 ] 0.5 \"x\"\n")
    , ("a whole number written with a point is one", compilesToJSON "let g : Document =\n  r = insert [ 1 | 2 ] 1 \"x\"\n"
                                                                   "{\"r\": [1, \"x\", 2]}")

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
    , ("distinct keeps records whose maplets differ only in order", compilesToJSON "import std/array\nlet g : Document =\n  r = array/length (array/distinct [ (a = 1; b = 2) | (b = 2; a = 1) ])\n"
                                                                   "{\"r\": 2}")

      -- Ordering and arithmetic
    , ("dates cannot be ordered: they are strings", failsWith "role = ArgumentOf (Primitive \"gt\") 1"
                                                              ("let g : Document =\n  r = d > d\n  where d = " <> date <> "\n"))
    , ("nor subtracted",                            failsWith "- takes two numbers."
                                                              ("let g : Document =\n  r = d - d\n  where d = " <> date <> "\n"))
    , ("strings cannot be ordered",                 failsWith "role = ArgumentOf (Primitive \"lt\") 1"
                                                              "let g : Document =\n  r = \"a\" < \"b\"\n")
    , ("a URI joins as a text does",                compilesToJSON "let g : Document =\n  r = (\"https://a.org/\" :: Uri) ++ \"x\"\n"
                                                                   "{\"r\": \"https://a.org/x\"}")

      -- Assertions check, and only #uri and #date convert a String
    , ("#number does not convert a string",         failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                              "let g : Document =\n  r = \"5\" :: Number\n")
    , ("a Uri does not accept a date",              failsWith "expectedRefinement = \"Uri\", actualRefinement = \"a text"
                                                              ("let g : Document =\n  r = " <> date <> " :: Uri\n"))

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
    , ("and named text in its errors",              failsWith "expectedRefinement = \"Text\"" "let g : Document =\n  a = 1 :: Text\n")
    , ("a line has no line break",                  compilesToJSON "let g : Document =\n  a = \"Spring\" :: Line\n  b = \"\" ∈ Line\n  c = \"a\\nb\" ∈ Line\n"
                                                                   "{\"a\": \"Spring\", \"b\": true, \"c\": false}")
    , ("none of Unicode's",                         compilesToJSON "let g : Document =\n  a = \"a\\rb\" ∈ Line\n  b = \"a\\u{2028}b\" ∈ Line\n  c = \"a\\u{85}b\" ∈ Line\n  d = \"a\\tb\" ∈ Line\n"
                                                                   "{\"a\": false, \"b\": false, \"c\": false, \"d\": true}")
    , ("a text with one is refused",                failsWith "actualRefinement = \"a text with a line break\"" "let g : Document =\n  a = \"a\\nb\" :: Line\n")
    , ("a number is no line",                       failsWith "expectedRefinement = \"Line\", actualRefinement = \"Number\"" "let g : Document =\n  a = 1 :: Line\n")
    , ("a uri, a date and a duration are lines",    compilesToJSON ("let g : Document =\n  a = (\"https://a.org/x\" :: Uri) ∈ Line\n  b = " <> date <> " ∈ Line\n  c = (\"P19D\" :: Duration) ∈ Line\n")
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
    date = "(\"2020-01-01T00:00:00Z\" :: Date)"


-- Operators take two operands, as every built-in takes a fixed number of arguments: nothing
-- is unrolled, and many values are an Array, folded. A case guard compares the case's
-- target with its one operand. A count that is wrong as written is an arity error.
operators :: Group
operators = Group "Operators: operands and desugaring"
    [ ("nested ++ under a built-in property",       compilesToJSON "let g : Document =\n  u = \"https://a.org/\" ++ (\"b/\" ++ \"c\") :: Uri\n"
                                                                   "{\"u\": \"https://a.org/b/c\"}")
    , ("thru under a built-in property",            compilesToJSON "let g : Document =\n  d = (\"2020-01-01T00:00:00Z\" :: Date) + thru (days 1) :: Date\n"
                                                                   "{\"d\": \"2020-01-02T23:59:59Z\"}")
    , ("thru shifts back with -",                   compilesToJSON "let g : Document =\n  d = (\"2020-01-03T00:00:00Z\" :: Date) - thru (days 1)\n"
                                                                   "{\"d\": \"2020-01-02T00:00:00Z\"}")
    , ("all and fold under a property",             compilesToJSON "let g : Document =\n  r = all [ 1 < 2 | 2 < 3 ] :: Boolean\n  s = fold [ 2 | 3 | 4 ] 1 ( * ) :: Number\n"
                                                                   "{\"r\": true, \"s\": 24}")
    , ("a typed function body",                     compilesToJSON "let f = \"https://a.org/\" ++ (\"b/\" ++ \"c\") :: Uri\nlet g : Document =\n  r = f\n"
                                                                   "{\"r\": \"https://a.org/b/c\"}")
    , ("a guard compares the target",               compilesToJSON "let size n =\n  n\n    | Gt 100 = \"large\"\n    | Lt 10 = \"small\"\n    | otherwise = \"medium\"\nlet g : Document =\n  a = size 150\n  b = size 5\n  c = size 50\n"
                                                                   "{\"a\": \"large\", \"b\": \"small\", \"c\": \"medium\"}")
    , ("a guard takes one operand",                 failsWith "IncorrectArity {nameOfFunc = \"lt\", expectNoArgs = 2, actualNoArgs = 3}"
                                                              "let g : Document =\n  r = 5\n        | Lt 10 20 = \"a\"\n        | otherwise = \"b\"\n")
    , ("a guard's argument is computed",            compilesToJSON "let g : Document =\n  r = 5 | Lt (fold [ 1 | 2 | 3 ] 0 (+)) = \"a\"\n        | otherwise = \"b\"\n"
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
    , ("a refinement of the module",                compilesToJSON (titled <> "let g : Document =\n  r = (_label = \"A\") :: Titled\n  s = (x = 1) ∈ Titled\n")
                                                                   "{\"r\": {\"_label\": \"A\"}, \"s\": false}")
    , ("which a value without it fails",            failsWith "expectedRefinement = \"Titled\""
                                                              (titled <> "let g : Document =\n  r = (x = 1) :: Titled\n"))
    , ("the refinement is a name, not a value",     compilesToJSON "let g : Document =\n  r = \"a\" :: Text\n  where text = 1\n"
                                                                   "{\"r\": \"a\"}")
    , ("a binding of satisfies does not capture ∈", compilesToJSON "let g : Document =\n  r = 1 ∈ Number\n  where satisfies = fn a b => \"mine\"\n"
                                                                   "{\"r\": true}")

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
    , ("as a case head",                            compilesToJSON "let g : Document =\n  r = 1 | Uri ∪ Date = \"when\"\n        | otherwise = \"other\"\n"
                                                                   "{\"r\": \"other\"}")
    , ("a union takes two types or more",           compilesToJSON "let f (x : Text ∪ Number ∪ Boolean) = x\nlet g : Document =\n  a = f true\n  b = \"x\" ∈ \"EUR\" ∪ \"GBP\" ∪ \"FRF\"\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("and so does an intersection",               compilesToJSON "let g : Document =\n  a = 3 ∈ Number ∩ Gt 1 ∩ Lt 5\n  b = 7 ∈ Number ∩ Gt 1 ∩ Lt 5\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("infix alike, one operator repeated",        compilesToJSON "let g : Document =\n  a = \"GBP\" ∈ \"EUR\" ∪ \"GBP\" ∪ \"FRF\"\n"
                                                                   "{\"a\": true}")
    , ("a chain is written as one set",             failsWith "expectedRefinement = \"\\\"EUR\\\" \\8746 \\\"GBP\\\" \\8746 \\\"FRF\\\"\""
                                                              "let f (c : \"EUR\" ∪ \"GBP\" ∪ \"FRF\") = c\nlet g : Document =\n  a = f \"USD\"\n")
    , ("a difference does not chain",               failsWith "unexpected '\\8726'"
                                                              "let f (x : Value ∖ Text ∖ Number) = x\nlet g : Document =\n  ok = 1\n")
    , ("an unknown refinement inside is reported",  failsWith "Unknown refinement: Titeld"
                                                              "let g : Document =\n  r = 1 :: Number ∪ Titeld\n")
    , ("an error inside a side stays that error",   failsWith "expectedRefinement = \"Text\""
                                                              (broken <> "let g : Document =\n  r = 1 :: Broken ∪ Number\n"))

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
    , ("as a case head",                            compilesToJSON "let g : Document =\n  r = [ 1 | 2 ] | Array Text = \"words\"\n                | otherwise = \"other\"\n"
                                                                   "{\"r\": \"other\"}")
    , ("an error inside an element's check stays",  failsWith "expectedRefinement = \"Text\""
                                                              (broken <> "let g : Document =\n  r = [ 1 ] :: Array Broken\n"))
    , ("a refinement over its own parts descends",  compilesToJSON ( "refinement Tree =\n  doc \"Its parts are trees.\"\n"
                                                                <> "  <n ∈ Record : (n | Record part -> ?p .. = p ∈ Array Tree\n"
                                                                <> "                   | otherwise = true)>\n"
                                                                <> "let g : Document =\n  r = (part = [ (part = [ ]) ]) ∈ Tree\n" )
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
    , ("a case branch names what it asks",          compilesToJSON ( "let describe r =\n  r | Record type -> \"Person\"; _label -> ?l .. = \"a person: \" ++ l\n"
                                                                <> "    | Record _label -> ?l .. = l\n    | otherwise = \"nothing\"\n"
                                                                <> "let g : Document =\n  a = describe (type = \"Person\"; _label = \"M\")\n"
                                                                <> "  b = describe (type = \"Group\"; _label = \"X\")\n  c = describe 3\n" )
                                                                   "{\"a\": \"a person: M\", \"b\": \"X\", \"c\": \"nothing\"}")
    , ("a binder's name is bound once",             failsWith "The parameter 'r' is bound more than once."
                                                              "let f (r : Record a -> ?r ..) = r\nlet g : Document =\n  r = 1\n")
    , ("a binder under ∪ names no one value",       failsWith "The binder ?x names no one value."
                                                              "let f (r : Record a -> ?x .. ∪ Record b -> ?y ..) = x\nlet g : Document =\n  r = 1\n")
    , ("as under Array",                            failsWith "The binder ?x names no one value."
                                                              "let f (r : Array (Record a -> ?x ..)) = r\nlet g : Document =\n  r = 1\n")
    , ("a branch's binders are its own",            failsWith "variableName = \"y\""
                                                              "let f r = (r | Record a -> ?x .. = y | otherwise = 1)\nlet g : Document =\n  r = f (a = 1)\n")
    , ("recursion through a binder descends",       compilesToJSON "let depth n : Number =\n  n | Record part -> ?p .. = 1 + depth p\n    | otherwise = 0\nlet g : Document =\n  r = depth (part = (part = (x = 1)))\n"
                                                                   "{\"r\": 2}")
    , ("a hole ends where infix closes",            compilesToJSON "let f (r : Record a -> ?x) = x\nlet g : Document =\n  r = f (a = 1)\n"
                                                                   "{\"r\": 1}")
    , ("nested, and in a union",                    compilesToJSON "let g : Document =\n  a = (t = (b = \"x\")) ∈ Record t -> (Record b -> Text ..) ..\n  b = (n = 1) ∈ Record s -> Text .. ∪ Record n -> Number ..\n"
                                                                   "{\"a\": true, \"b\": true}")
    , ("in a binder",                               compilesToJSON "let label_of (r : Record label -> Text ..) : Text = get r label\nlet g : Document =\n  r = label_of (label = \"a\")\n"
                                                                   "{\"r\": \"a\"}")
    , ("as a case head",                            compilesToJSON "let g : Document =\n  r = (part = [ ]) | Record part -> Array .. = \"node\"\n                   | otherwise = \"leaf\"\n"
                                                                   "{\"r\": \"node\"}")
    , ("an error inside a key's check stays",       failsWith "expectedRefinement = \"Text\""
                                                              (broken <> "let g : Document =\n  r = (k = 1) :: Record k -> Broken ..\n"))
    , ("a refinement through its own keys descends", compilesToJSON "refinement Tree =\n  doc \"A leaf, or parts that are trees.\"\n  <n ∈ Record : n ∈ Record leaf -> Text .. ∪ Record part -> (Array Tree) ..>\nlet g : Document =\n  r = (part = [ (leaf = \"a\") ]) ∈ Tree\n"
                                                                   "{\"r\": true}")
    , ("a record type is read",                     compilesToJSON "let f (r : Record label -> Text; part -> (Array Record) ..) = r\nlet g : Document =\n  ok = 1\n"
                                                                   "{\"ok\": 1}")
    , ("(record) is read too",                      compilesToJSON "let f (r : Record) = r\nlet g : Document =\n  ok = 1\n"
                                                                   "{\"ok\": 1}")
    , ("a key written twice is no type",            failsWith "This is not a type."
                                                              "let f (r : Record k -> Text; k -> Number) = r\nlet g : Document =\n  ok = 1\n")
    , ("a record type with keys does not warn",          compilesWithoutWarnings "let f (r : Record k -> Text ..) = r\nlet g : Document =\n  ok = 1\n")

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

    , ("document does not warn",                    compilesWithoutWarnings "let g : Document =\n  r = 1\n")
    , ("an assertion asserts",                      compilesToJSON "let g : Document =\n  r = \"a\" :: Text\n"
                                                                   "{\"r\": \"a\"}")
    , ("the current spellings do not warn",         compilesWithoutWarnings "let f (n : Number) : Record =\n  n = n\nlet g : Document =\n  r = f 1\n  q = 1 ∈ Number\n  e = empty :: Record\n")

      -- Ouro has no triple-quoted strings: """Spring""" is three strings
    , ("three strings, side by side",                      compilesToJSON "let g : Document =\n  r = [ \"\" | \"Spring\" | \"\" ]\n"
                                                                   "{\"r\": [\"\", \"Spring\", \"\"]}")
    , ("two strings written apart do not warn",     compilesWithoutWarnings "let g : Document =\n  r = [ \"\" | \"x\" ]\n")
    , ("nor does an empty string",                  compilesWithoutWarnings "let g : Document =\n  r = \"\"\n")

      -- '<' and '>' delimit an infix expression, its '<' written against the first operand and
      -- its '>' against the last; written apart, they are lt and gt. ≤ ≥ ≠ are leq geq neq
    , ("> apart is gt",                             compilesToJSON "let g : Document =\n  a = 1 > 2\n  b = 2 > 1\n"
                                                                    "{\"a\": false, \"b\": true}")
    , ("as a relation in a type",                   compilesToJSON "let g : Document =\n  a = 1700 :: Gt 1600\n  b = 5 ∈ Lt 3\n  c = 5\n        | Gt 3 = \"big\"\n        | otherwise = \"small\"\n"
                                                                    "{\"a\": 1700, \"b\": false, \"c\": \"big\"}")
    , ("infix inside infix is unchanged",           compilesToJSON "let g : Document =\n  r = 1 < 2 and 3 > 2\n"
                                                                    "{\"r\": true}")
    , ("≤ ≥ ≠ are leq geq neq",                     compilesToJSON "let g : Document =\n  a = 2 <= 2\n  b = 3 >= 4\n  c = 1 != 2\n  d = 5 :: Geq 1 ∩ Leq 9\n"
                                                                    "{\"a\": true, \"b\": false, \"c\": true, \"d\": 5}")
    , ("/= is now !=",                              failsWith "'(/=)' is now '!=': a != b"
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
    , ("-> is a name of its own",                   compilesToJSON "let g : Document =\n  r = 1 |> (+) 2\n"
                                                                   "{\"r\": 3}")
    , ("a bare thru is not a value",                failsWith "thru"
                                                              "let g : Document =\n  r = thru (days 1) :: Date\n")
    ]
    where
    titled = "refinement Titled =\n  <r ∈ Record : r ∈ Has _label>\n"
    -- A refinement whose body is itself refused, asserting its subject a text
    broken = "refinement Broken =\n  <x ∈ Number : (x :: Text) == \"s\">\n"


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
    , ("the kind is a record or an array",          failsWith "make makes a record or an array"
                                                              "let g : Document =\n  r = make string \"a\"\n")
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
    , ("array builds an Array of computed values",  compilesToJSON "let g : Document =\n  r = [ 1 + 1 | \"a\" ]\n"
                                                                   "{\"r\": [2, \"a\"]}")
    , ("and of no values, an empty one",            compilesToJSON "let g : Document =\n  r = [ ]\n"
                                                                   "{\"r\": []}")
    , ("and without a warning",                     compilesWithoutWarnings "let g : Document =\n  r = [ 1 | 2 ]\n")
    , ("list, its old name, is an error naming it", failsWith "'list' is now an array: [ 1 | 2 | 3 ]."
                                                              "let g : Document =\n  r = list 1 2\n")
    , ("inside a procedure too",                    failsWith "'list' is now an array"
                                                              "let f (n : Number) : Array = list n\nlet g : Document =\n  r = f 1\n")
    , ("but a module may define its own list",      compilesToJSON "let list (s : Text) : Text = s\nlet g : Document =\n  r = list \"a\"\n"
                                                                   "{\"r\": \"a\"}")
    , ("linked-art builds its arrays with array",   compilesWithoutWarnings "import linked_art/base\nimport linked_art/actor\nimport linked_art/digital\nimport linked_art/exhibition\nimport linked_art/object\nimport linked_art/provenance\nlet g : Document =\n  r = 1\n")
    ]


-- Calendar arithmetic. Months and years clip to the end of a shorter month instead of
-- rolling over into the next one, so a shift never skips past the month it lands in.
dates :: Group
dates = Group "Dates: calendar arithmetic"
    [ ("a month after 31 January is 29 February",   compilesToJSON (doc' [ "r = shift/forward " <> date "2020-01-31" <> " (months 1)" ])
                                                                   "{\"r\": \"2020-02-29T00:00:00Z\"}")
    , ("or 28 February outside a leap year",        compilesToJSON (doc' [ "r = shift/forward " <> date "2021-01-31" <> " (months 1)" ])
                                                                   "{\"r\": \"2021-02-28T00:00:00Z\"}")
    , ("a month after 31 May is 30 June",           compilesToJSON (doc' [ "r = shift/forward " <> date "2020-05-31" <> " (months 1)" ])
                                                                   "{\"r\": \"2020-06-30T00:00:00Z\"}")
    , ("a month before 31 March is 29 February",    compilesToJSON (doc' [ "r = shift/backward " <> date "2020-03-31" <> " (months 1)" ])
                                                                   "{\"r\": \"2020-02-29T00:00:00Z\"}")
    , ("a year after 29 February is 28 February",   compilesToJSON (doc' [ "r = shift/forward " <> date "2020-02-29" <> " (years 1)", "s = shift/forward " <> date "2020-02-29" <> " (years 4)" ])
                                                                   "{\"r\": \"2021-02-28T00:00:00Z\", \"s\": \"2024-02-29T00:00:00Z\"}")
    , ("through a month ends that month",           compilesToJSON (doc' [ "r = shift/forward_through " <> date "2020-01-31" <> " (months 1)", "s = shift/forward_through " <> date "2020-01-31" <> " (months 0)" ])
                                                                   "{\"r\": \"2020-02-29T23:59:59Z\", \"s\": \"2020-01-31T23:59:59Z\"}")

      -- A year has at least four digits, as ISO 8601 and xsd:dateTime require
    , ("a year before 1000 keeps its leading zeros", compilesToJSON "let g : Document =\n  d = \"0079-08-24T12:00:00Z\" :: Date\n"
                                                                   "{\"d\": \"0079-08-24T12:00:00Z\"}")
    , ("as its arithmetic and to-string do",        compilesToJSON "let g : Document =\n  d = shift/forward (\"0079-08-24T12:00:00Z\" :: Date) (days 2)\n  s = to_string (\"0079-08-24T12:00:00Z\" :: Date)\n"
                                                                   "{\"d\": \"0079-08-26T12:00:00Z\", \"s\": \"0079-08-24T12:00:00Z\"}")
    , ("a year of fewer than four digits is not a date", failsWith "a text that is not a date"
                                                                   "let g : Document =\n  d = \"81-01-01T00:00:00Z\" :: Date\n")
    , ("nor through linked-art/time",                      failsWith "a text that is not a date"
                                                                   "import linked_art/time\nlet g : Document =\n  d = time/year \"81\"\n")
    , ("through a year ends that year",             compilesToJSON (doc' [ "r = shift/forward_through " <> date "2020-02-29" <> " (years 1)" ])
                                                                   "{\"r\": \"2021-12-31T23:59:59Z\"}")
    , ("days do not clip",                          compilesToJSON (doc' [ "r = shift/forward " <> date "2020-01-31" <> " (days 30)" ])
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
    , ("shift moves a date",                        compilesToJSON (doc' [ "a = shift " <> date "2020-01-31" <> " (days 1)", "b = shift " <> date "2020-01-31" <> " (months 1)" ])
                                                                   "{\"a\": \"2020-02-01T00:00:00Z\", \"b\": \"2020-02-29T00:00:00Z\"}")
      -- A unit's amount is a magnitude, never below 0: the direction is the shift's
    , ("a unit refuses a negative amount",          failsWith "expectedRefinement = \"Natural\", actualRefinement = \"a negative integer\""
                                                              (doc' [ "r = shift " <> date "2020-03-31" <> " (months (0 - 1))" ]))
    , ("its role the unit's argument",              failsWith "role = ArgumentOf (Primitive \"days\") 1"
                                                              "let g : Document =\n  r = days (0 - 2)\n")
    , ("and so do seconds, fractions and all",      failsWith "shift/backward moves a date back"
                                                              "let g : Document =\n  r = seconds (0 - 0.5)\n")
    , ("an amount of 0 is a duration",              compilesToJSON "let g : Document =\n  r = days 0\n  s = seconds 0\n"
                                                                   "{\"r\": \"P0D\", \"s\": \"PT0S\"}")
    , ("through a thru, forwards",                  compilesToJSON (doc' [ "r = shift " <> date "2020-01-31" <> " (thru (days 1))" ])
                                                                   "{\"r\": \"2020-02-01T23:59:59Z\"}")
    , ("on a string, unasserted",                   compilesToJSON "let g : Document =\n  r = shift \"2020-01-31T00:00:00Z\" (days 1)\n"
                                                                   "{\"r\": \"2020-02-01T00:00:00Z\"}")
    , ("a string that is no date is refused",       failsWith "actualRefinement = \"a text that is not a date\""
                                                              "let g : Document =\n  r = shift \"tomorrow\" (days 1)\n")
    , ("as is a value that is no duration",         failsWith "role = ArgumentOf (Primitive \"shift\") 2"
                                                              (doc' [ "r = shift " <> date "2020-01-31" <> " 1" ]))
    , ("shift takes two operands",                  failsWith "shift takes a date, then the duration"
                                                              (doc' [ "r = shift " <> date "2020-01-31" ]))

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
    , ("a string that is no date",                  failsWith "actualRefinement = \"a text that is not a date\""
                                                              "let g : Document =\n  a = shift/forward \"tomorrow\" (days 1)\n")
    , ("and a value that is no duration",           failsWith "expectedRefinement = \"Duration\", actualRefinement = \"Number\""
                                                              "let g : Document =\n  a = shift/forward \"2020-01-31T00:00:00Z\" 1\n")
    , ("date/before and date/after compare instants", compilesToJSON "let g : Document =\n  a = date/before \"2020-01-01T00:00:00Z\" \"2020-01-02T00:00:00Z\"\n  b = date/after \"2020-01-01T00:00:00Z\" \"2020-01-02T00:00:00Z\"\n  c = date/before \"2020-01-01T00:00:00Z\" \"2020-01-01T00:00:00Z\"\n"
                                                                   "{\"a\": true, \"b\": false, \"c\": false}")
    , ("the shifts warn of nothing",                compilesWithoutWarnings "let g : Document =\n  a = shift/forward \"2020-01-31T00:00:00Z\" (days 1)\n  b = shift/backward_through \"2020-01-31T00:00:00Z\" (days 1)\n")

      -- The old spellings still shift, each warned of with what replaces it
    , ("+ of a date and a duration is refused",     failsWith "expectedRefinement = \"Number\""
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" + days 1\n")
    , ("as - is",                                   warnsWith "'date - duration' is now written 'shift/backward'"
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" - days 1\n")
    , ("+ of thru, with the shift through",         warnsWith "'date + duration' is now written 'shift/forward_through'"
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" + thru (days 1)\n")
    , ("- of thru, backward",                       warnsWith "'date - duration' is now written 'shift/backward_through'"
                                                              "let g : Document =\n  a = \"2020-01-03T00:00:00Z\" - thru (days 1)\n")
    , ("the old shift, either way",                 warnsWith "'shift' is now written 'shift/forward or shift/backward'"
                                                              (doc' [ "a = shift \"2020-01-03T00:00:00Z\" (days 1)" ]))
    , ("and through a thru, forward",               warnsWith "'shift' is now written 'shift/forward_through'"
                                                              "let g : Document =\n  a = shift \"2020-01-03T00:00:00Z\" (thru (days 1))\n")
    , ("the old spellings shift as the new",        compilesToJSON (doc' [ "a = shift \"2020-01-03T00:00:00Z\" (days 1)", "b = shift \"2020-01-03T00:00:00Z\" (thru (days 1))"
                                                                         , "c = \"2020-01-03T00:00:00Z\" + thru (days 1)", "d = \"2020-01-03T00:00:00Z\" - thru (days 1)" ])
                                                                   "{\"a\": \"2020-01-04T00:00:00Z\", \"b\": \"2020-01-04T23:59:59Z\", \"c\": \"2020-01-04T23:59:59Z\", \"d\": \"2020-01-02T00:00:00Z\"}")
    , ("a thru outside a shift is unbound",         failsWith "ScopeError {variableName = \"thru\"}"
                                                              "let g : Document =\n  a = thru (days 1)\n")
    ]

    where
    date day = "(\"" <> day <> "T00:00:00Z\" :: Date)"
    -- A document of these lines
    doc' items = "let g : Document =\n" <> T.concat [ "  " <> item <> "\n" | item <- items ]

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
    , ("a fraction of a day is refused",            failsWith "expectedRefinement = \"Natural\", actualRefinement = \"a number with a fraction\""
                                                              "let g : Document =\n  a = days 1.5\n")
    , ("as is an amount that is not finite",        failsWith "expectedRefinement = \"Natural\", actualRefinement = \"a number that is not finite\""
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
    , ("\955 is fn",                         compilesToJSON "let g : Document =\n  r = inc 1\n  where inc = \955 x => x + 1\n"
                                                                 "{\"r\": 2}")
    , ("\955x is an ordinary name",          compilesToJSON "let g : Document =\n  r = λx\n  where λx = 1\n"
                                                                 "{\"r\": 1}")

      -- The symbols of logic and sets are their names
    , ("\172 \8743 \8744 are not, and, or",  compilesToJSON "let g : Document =\n  a = not true\n  b = true and false\n  c = false or true\n"
                                                                 "{\"a\": false, \"b\": false, \"c\": true}")
    , ("an array's set operations are std/array's", compilesToJSON "import std/array\nlet g : Document =\n  a = array/union [ 1 ] [ 2 ]\n  b = array/intersect [ 1 | 2 ] [ 2 ]\n  c = array/setminus [ 1 | 2 ] [ 2 ]\n  d = array/subset [ 1 ] [ 1 | 2 ]\n"
                                                                            "{\"a\": [1, 2], \"b\": [2], \"c\": [1], \"d\": true}")
    , ("= and /= are eq and neq",            compilesToJSON "let g : Document =\n  a = 1 == 1\n  b = 1 != 2\n  d = 3\n        | Eq 3 = \"three\"\n        | otherwise = \"other\"\n"
                                                                 "{\"a\": true, \"b\": true, \"d\": \"three\"}")
    , ("and its unions and intersections",          compilesToJSON "import std/array\nlet g : Document =\n  a = array/unions [ [ 1 ] | [ 2 ] ]\n  b = array/intersections [ [ 1 | 2 ] | [ 2 ] ]\n"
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
    [ ("in an imported module, in its file", importsFailAt "SYN0000" ("open.ouro", 3, 1) ["unexpected end of input", "')'"] [("open", "export f\nlet f = (1 + 2\n")]
                                                           "import open\nlet g : Document =\n  r = open/f\n")
    , ("a text left open, at the input's end", importsFailAt "SYN0000" ("inline-test", 3, 1) ["unexpected end of input"] []
                                                           "let g : Document =\n  r = \"open\n")
    , ("a closed string is not affected",    compilesToJSON "let g : Document =\n  r = \"x\"\n  s = \"y\"\n"
                                                           "{\"r\": \"x\", \"s\": \"y\"}")
    ]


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
      ("to-string writes a Number as the output does", compilesToJSON "let g : Document =\n  a = to_string 42\n  b = to_string 4.9\n  c = to_string 123456789\n  d = to_string (0 - 0.5)\n  e = to_string (0.1 + 0.2)\n"
                                                                   "{\"a\": \"42\", \"b\": \"4.9\", \"c\": \"123456789\", \"d\": \"-0.5\", \"e\": \"0.30000000000000004\"}")
    , ("and a Boolean, a String, a URI and a Date",   compilesToJSON "let g : Document =\n  a = to_string true\n  b = to_string \"x\"\n  c = to_string (\"https://a.org/1\" :: Uri)\n  d = to_string (\"1642-01-01T00:00:00Z\" :: Date)\n"
                                                                   "{\"a\": \"true\", \"b\": \"x\", \"c\": \"https://a.org/1\", \"d\": \"1642-01-01T00:00:00Z\"}")
    , ("so a number can be part of an id",          compilesToJSON "let g : Document =\n  id = \"https://a.org/coin/\" ++ to_string 7\n"
                                                                   "{\"id\": \"https://a.org/coin/7\"}")
    , ("a Record has no single text",               failsWith "role = ArgumentOf (Primitive \"to-string\") 1"
                                                              "let g : Document =\n  r = to_string (a = 1)\n")
    , ("to-string takes one argument",              failsWith "IncorrectArity"
                                                              "let g : Document =\n  r = to_string 1 2\n")
    , ("an error in an argument is passed on",      failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                              "let g : Document =\n  r = to_string (1 + \"a\")\n")

      -- split and join
    , ("split takes a String apart at a separator",  compilesToJSON "import std/text\nlet g : Document =\n  a = text/split \"Manet, Monet\" \", \"\n  b = text/split \"Manet\" \",\"\n  c = text/split \"a,,b\" \",\"\n"
                                                                   "{\"a\": [\"Manet\", \"Monet\"], \"b\": [\"Manet\"], \"c\": [\"a\", \"\", \"b\"]}")
    , ("a separator is at least one character",     failsWith "a separator of at least one character"
                                                              "import std/text\nlet g : Document =\n  r = text/split \"abc\" \"\"\n")
    , ("join_with puts texts together with a separator", compilesToJSON "import std/text\nlet g : Document =\n  a = text/join_with [ \"a\" | \"b\" ] \", \"\n  b = text/join_with [ ] \"-\"\n  c = text/join_with (text/split \"a b\" \" \") \"-\"\n"
                                                                   "{\"a\": \"a, b\", \"b\": \"\", \"c\": \"a-b\"}")
    , ("join_with takes only texts",                failsWith "expectedRefinement = \"Array Text\""
                                                              "import std/text\nlet g : Document =\n  r = text/join_with [ 1 | 2 ] \",\"\n")
    , ("so a number is written with to_string first", compilesToJSON "import std/text\nlet g : Document =\n  r = text/join_with (map [ 1 | 2 | 3 ] to_string) \"-\"\n"
                                                                   "{\"r\": \"1-2-3\"}")

      -- case and white space
    , ("upper-case, lower-case and trim",           compilesToJSON "import std/text\nlet g : Document =\n  a = text/upper_case \"dutch\"\n  b = text/lower_case \"MANET\"\n  c = text/trim \"  Manet  \"\n"
                                                                   "{\"a\": \"DUTCH\", \"b\": \"manet\", \"c\": \"Manet\"}")
    , ("each takes a String",                       failsWith "role = ArgumentOf (Primitive \"upper-case\") 1"
                                                              "import std/text\nlet g : Document =\n  r = text/upper_case 1\n")
    , ("they thread, the string first",             compilesToJSON "import std/text\nlet g : Document =\n  r = \"  dutch \" |> text/trim |> text/upper_case\n"
                                                                   "{\"r\": \"DUTCH\"}")

      -- starts-with and ends-with
    , ("starts-with and ends-with",                 compilesToJSON "import std/text\nlet g : Document =\n  a = text/starts_with \"https://a.org\" \"https\"\n  b = text/ends_with \"C-0042\" \"42\"\n  c = text/starts_with \"a\" \"abc\"\n"
                                                                   "{\"a\": true, \"b\": true, \"c\": false}")

      -- slice
    , ("slice takes characters from start up to end", compilesToJSON "import std/text\nlet g : Document =\n  a = text/slice \"C-0042\" 2 6\n  b = text/slice \"C-0042\" (0 - 4) 6\n  c = text/slice \"C-0042\" 2 (0 - 1)\n  d = text/slice \"C-0042\" 0 0\n"
                                                                   "{\"a\": \"0042\", \"b\": \"0042\", \"c\": \"004\", \"d\": \"\"}")
    , ("an index outside the String is an error",   failsWith "a start and an end within the String's 6 characters"
                                                              "import std/text\nlet g : Document =\n  r = text/slice \"C-0042\" 2 9\n")
    , ("as is an end before the start",             failsWith "the start first"
                                                              "import std/text\nlet g : Document =\n  r = text/slice \"C-0042\" 4 2\n")
    , ("an index is a whole number",                failsWith "expectedRefinement = \"Integer\", actualRefinement = \"a number with a fraction\""
                                                              "import std/text\nlet g : Document =\n  r = text/slice \"abc\" 0.5 1\n")

      -- pad-start
    , ("pad-start pads to a width",                 compilesToJSON "import std/text\nlet g : Document =\n  a = text/pad_start \"42\" 4 \"0\"\n  b = text/pad_start \"12345\" 4 \"0\"\n"
                                                                   "{\"a\": \"0042\", \"b\": \"12345\"}")
    , ("with one character",                        failsWith "one character to pad with"
                                                              "import std/text\nlet g : Document =\n  r = text/pad_start \"42\" 4 \"00\"\n")
    , ("so an accession number can be built",       compilesToJSON "import std/text\nlet g : Document =\n  r = \"C-\" ++ text/pad_start (to_string 7) 4 \"0\"\n"
                                                                   "{\"r\": \"C-0007\"}")

      -- Building strings: + joins two, -> threads the pieces in one by one
    , ("a text of many pieces is built with |>",    compilesToJSON "let g : Document =\n  r = \"https://example.org/\" |> (++) kind |> (++) \"/\" |> (++) slug\n  where kind = \"place\"\n        slug = \"amsterdam\"\n"
                                                                   "{\"r\": \"https://example.org/place/amsterdam\"}")
    , ("a fn puts the value anywhere",              compilesToJSON "import std/text\nlet g : Document =\n  r = 7 |> to_string |> text/pad_start 4 \"0\" |> (fn s => \"C-\" ++ s)\n"
                                                                   "{\"r\": \"C-0007\"}")
    , ("an Array of pieces is folded from \"\"",    compilesToJSON "let g : Document =\n  r = [ \"https://example.org/\" | kind ] |> fold \"\" (++)\n  where kind = \"place\"\n"
                                                                   "{\"r\": \"https://example.org/place\"}")
    , ("or joined with a separator",                compilesToJSON "import std/text\nlet g : Document =\n  r = [ \" Manet\" | \"Proust \" ] |> map text/trim |> text/join_with \", \"\n"
                                                                   "{\"r\": \"Manet, Proust\"}")

      -- ranges, Haskell's, both ends included
    , ("a range counts from start to end",          compilesToJSON "let g : Document =\n  a = [1 .. 5]\n  b = [0 .. 0]\n  c = [5 .. 1]\n  d = [0 - 2 .. 2]\n"
                                                                   "{\"a\": [1, 2, 3, 4, 5], \"b\": [0], \"c\": [], \"d\": [-2, -1, 0, 1, 2]}")
    , ("its ends are expressions",                  compilesToJSON "import std/array\nlet g : Document =\n  a = [1 .. n]\n  b = [1 .. array/length xs]\n  c = [1 .. 2]\n  where n  = 3\n        xs = [ \"a\" | \"b\" ]\n"
                                                                   "{\"a\": [1, 2, 3], \"b\": [1, 2], \"c\": [1, 2]}")
    , ("so numbered ids need no list",              compilesToJSON "import std/text\nlet g : Document =\n  r = map [1 .. 3] (fn n => \"C-\" ++ text/pad_start (to_string n) 4 \"0\")\n"
                                                                   "{\"r\": [\"C-0001\", \"C-0002\", \"C-0003\"]}")
    , ("an end is a whole number",                  failsWith "a whole number at each end of a range"
                                                              "let g : Document =\n  r = [1 .. 2.5]\n")

      -- zip
    , ("zip pairs two Arrays",                      compilesToJSON "import std/array\nlet g : Document =\n  a = array/zip [ 1 | 2 ] [ \"a\" | \"b\" ]\n  b = array/zip [ ] [ ]\n"
                                                                   "{\"a\": [[1, \"a\"], [2, \"b\"]], \"b\": []}")
    , ("so a range numbers a list",                 compilesToJSON "import std/array\nlet g : Document =\n  r = map (array/zip [1 .. 2] [ 3.72 | 3.36 ]) (fn pair => (pair | [ ?n | ?grams ] = (n = n; grams = grams) | otherwise = (n = 0; grams = 0)))\n"
                                                                   "{\"r\": [{\"n\": 1, \"grams\": 3.72}, {\"n\": 2, \"grams\": 3.36}]}")
    , ("Arrays of different lengths are an error",  failsWith "two Arrays of the same length"
                                                              "import std/array\nlet g : Document =\n  r = array/zip [1 .. 3] [ \"a\" | \"b\" ]\n")
    , ("zip takes Arrays",                          failsWith "role = ArgumentOf (Primitive \"zip\") 2"
                                                              "import std/array\nlet g : Document =\n  r = array/zip [ 1 | 2 ] \"ab\"\n")

      -- replace-all
    , ("replace-all replaces every one",            compilesToJSON "import std/text\nlet g : Document =\n  r = text/replace_all \"a b c\" \" \" \"-\"\n"
                                                                   "{\"r\": \"a-b-c\"}")
    , ("of at least one character",                 failsWith "a String of at least one character to replace"
                                                              "import std/text\nlet g : Document =\n  r = text/replace_all \"abc\" \"\" \"-\"\n")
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
    , ("exists finds an element",                compilesToJSON "let g : Document =\n  r = exists [ 1 | 2 | 3 ] (fn x => x > 2)\n"
                                                                "{\"r\": true}")
    , ("exists of nothing is false",             compilesToJSON "let g : Document =\n  r = exists [ ] (fn x => x > 2)\n"
                                                                "{\"r\": false}")
    , ("forall checks each element",             compilesToJSON "let g : Document =\n  a = forall [ 1 | 2 | 3 ] (fn x => x > 0)\n  b = forall [ 1 | 2 | 3 ] (fn x => x > 1)\n"
                                                                "{\"a\": true, \"b\": false}")
    , ("forall of nothing is true",              compilesToJSON "let g : Document =\n  r = forall [ ] (fn x => x > 2)\n"
                                                                "{\"r\": true}")
    , ("exists stops at the deciding element",   compilesToJSON "import std/text\nlet g : Document =\n  r = exists [ \"ab\" | 5 ] (fn x => text/length x > 1)\n"
                                                                "{\"r\": true}")
    , ("forall stops at the deciding element",   compilesToJSON "import std/text\nlet g : Document =\n  r = forall [ \"ab\" | 5 ] (fn x => text/length x > 5)\n"
                                                                "{\"r\": false}")
    , ("none is not exists",                     compilesToJSON "let g : Document =\n  r = not (exists [ 1 | 2 ] (fn x => x == 3))\n"
                                                                "{\"r\": true}")
    , ("omits is true when no element answers true", compilesToJSON "let g : Document =\n  a = omits [ 1 | 2 ] (fn x => x > 2)\n  b = omits [ 1 | 5 ] (fn x => x > 2)\n"
                                                                    "{\"a\": true, \"b\": false}")
    , ("omits of nothing is true",               compilesToJSON "let g : Document =\n  r = omits [ ] (fn x => x > 2)\n"
                                                                "{\"r\": true}")
    , ("omits stops at the deciding element",    compilesToJSON "import std/text\nlet g : Document =\n  r = omits [ \"ab\" | 5 ] (fn x => text/length x > 1)\n"
                                                                "{\"r\": false}")
    , ("omits finds no contradiction",           compilesToJSON "import std/array\nlet g : Document =\n  r = omits tp46 (fn x => array/contains ntp46 x)\n  where\n    tp46 = [ \"a\" | \"b\" ]\n    ntp46 = [ \"c\" ]\n"
                                                                "{\"r\": true}")
    , ("omits needs a function",                 failsWith "a function for omits to call"
                                                           "let g : Document =\n  r = omits [ 1 | 2 ] 1\n")
    , ("omits can name a function",              compilesToJSON "let omits x = x\nlet g : Document =\n  r = omits 1\n"
                                                           "{\"r\": 1}")
    , ("filter keeps the matching elements",     compilesToJSON "let g : Document =\n  r = filter [ 1 | 2 | 3 ] (fn x => x > 1)\n"
                                                                "{\"r\": [2, 3]}")
    , ("filter with has",                        compilesToJSON "let g : Document =\n  r = filter [ (name = \"a\") | (id = 1) ] (fn p => has p name)\n"
                                                                "{\"r\": [{\"name\": \"a\"}]}")
    , ("a fn for the array",                     compilesToJSON "let g : Document =\n  r = big [ 1 | 5 ]\n  where big = fn xs => exists xs (fn x => x > 2)\n"
                                                                "{\"r\": true}")
    , ("the answer must be a Boolean",           failsWith "expectedRefinement = \"Boolean\""
                                                           "let g : Document =\n  r = exists [ 1 | 2 ] (fn x => x + 1)\n")
    , ("exists needs a function",                failsWith "a function for exists to call"
                                                           "let g : Document =\n  r = exists [ 1 | 2 ] 1\n")
    , ("forall needs an Array",                  failsWith "an Array for forall to go through"
                                                           "let g : Document =\n  r = forall 5 (fn x => x > 1)\n")
    , ("exists can name a function",             compilesToJSON "let exists x = x\nlet g : Document =\n  r = exists 1\n"
                                                           "{\"r\": 1}")

      -- contains and distinct
    , ("array/contains looks in an Array",       compilesToJSON "import std/array\nlet g : Document =\n  a = array/contains [ 1 | 2 | 3 ] 2\n  b = array/contains [ 1 | 2 ] 5\n"
                                                                "{\"a\": true, \"b\": false}")
    , ("and compares records by value",          compilesToJSON "import std/array\nlet g : Document =\n  r = array/contains [ (a = 1) ] (a = 1)\n"
                                                                "{\"r\": true}")
    , ("text/contains looks in a text",          compilesToJSON "import std/text\nlet g : Document =\n  a = text/contains \"Amsterdam\" \"dam\"\n  b = text/contains \"Amsterdam\" \"x\"\n"
                                                                "{\"a\": true, \"b\": false}")
    , ("array/contains cannot compare functions", failsWith "expectedRefinement = \"Array Data\""
                                                           "import std/array\nlet g : Document =\n  r = array/contains [ (fn x => x) ] 1\n")
    , ("array/contains needs an Array",          failsWith "role = ArgumentOf (Primitive \"array/contains\") 1"
                                                           "import std/array\nlet g : Document =\n  r = array/contains 5 1\n")
    , ("distinct keeps the first of each",       compilesToJSON "import std/array\nlet g : Document =\n  r = array/distinct [ 1 | 2 | 1 | 3 | 2 ]\n"
                                                                "{\"r\": [1, 2, 3]}")
    , ("distinct of nothing is nothing",         compilesToJSON "import std/array\nlet g : Document =\n  r = array/distinct [ ]\n"
                                                                "{\"r\": []}")
    , ("distinct needs an Array",                failsWith "role = ArgumentOf (Primitive \"distinct\") 1"
                                                           "import std/array\nlet g : Document =\n  r = array/distinct \"aa\"\n")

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
    , ("get is warned of, a binder in its place", warnsWith "'get' is now written 'a binder where the record is asked: (r : Record k -> ?v ..), or r | Record k -> ?v .. = \8230'"
                                                           "let g : Document =\n  r = get (x = 1) x\n")
    , ("with a path or an index alike",          warnsWith "'get' is now written"
                                                           "let g : Document =\n  a = get (x = (y = 1)) x y\n  b = get [ 1 | 2 ] 0\n")
    , ("a path in has is warned of",             warnsWith "'a path in has' is now written 'has of one key, and a nested type: Record a -> Has b ..'"
                                                           "let g : Document =\n  r = has (x = (y = 1)) x y\n")
    , ("as is an index in has",                  warnsWith "'an index in has' is now written 'a case on the array: xs | [ ?first | ?..rest ] = \8230'"
                                                           "let g : Document =\n  r = has [ 1 | 2 ] 0\n")
    , ("has of one key is not",                  compilesWithoutWarnings "let g : Document =\n  b = has (x = 1) x\n")
    , ("nor is image's path",                    compilesWithoutWarnings "let g : Document =\n  r = image (x = (y = 1)) x y\n")

      -- Retired until 0.10.0.0: (record :k p), and record patterns, which a refinement with
      -- binders asks; array patterns wait for size and slices, a record's rest for anything
    , ("(record <k ↦ p>) is not",                compilesWithoutWarnings "let f (r : Record x -> Number ..) : Number = 1\nlet g : Document =\n  r = f (x = 1)\n")
      -- A fn's record pattern is the Lisp's, going with it
    , ("an array pattern is not, yet",           compilesWithoutWarnings "let g : Document =\n  r = [ 1 | 2 ]\n        | [?a | ?b] = a\n        | otherwise = 0\n")
    , ("nor a branch asking a refinement",       compilesWithoutWarnings "let g : Document =\n  r = (x = 1)\n        | Record x -> ?v = v\n        | otherwise = 0\n")

      -- indexes in paths
    , ("get takes an index into an Array",       compilesToJSON "let g : Document =\n  r = get (k = [ (a = 1) | (a = 2) ]) k 1 a\n"
                                                                "{\"r\": 2}")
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
    , ("image takes a fn",                       compilesToJSON "let g : Document =\n  r = map [ (k = 1) | (k = [ 2 | 3 ]) ] (fn r => image r k)\n"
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
    , ("union joins without repeats",            compilesToJSON "import std/array\nlet g : Document =\n  a = array/union [ 1 | 2 ] [ 2 | 3 ]\n  b = array/union [ 1 | 1 ] [ ]\n"
                                                                "{\"a\": [1, 2, 3], \"b\": [1]}")
    , ("intersect keeps what both share",        compilesToJSON "import std/array\nlet g : Document =\n  a = array/intersect [ 1 | 2 | 3 ] [ 3 | 2 | 4 ]\n  b = array/intersect [ 1 | 2 ] [ 3 ]\n"
                                                                "{\"a\": [2, 3], \"b\": []}")
    , ("setminus removes the second",            compilesToJSON "import std/array\nlet g : Document =\n  a = array/setminus [ 1 | 2 | 3 ] [ 2 ]\n  c = array/setminus [ 1 | 1 | 2 ] [ ]\n"
                                                                "{\"a\": [1, 3], \"c\": [1, 2]}")
    , ("a set operation takes two sets",         failsWith "union takes two Arrays: union [1 2] [2 3] is every value of either. For more, unions takes one Array of them: unions [a | b | c]."
                                                           "import std/array\nlet g : Document =\n  r = array/union [ 1 ] [ 2 ] [ 1 | 3 ]\n")
    , ("many sets are unions over an Array",     compilesToJSON "import std/array\nlet g : Document =\n  a = array/unions [ [ 1 ] | [ 2 ] | [ 1 | 3 ] ]\n  b = array/intersections [ [ 1 | 2 | 3 ] | [ 2 | 3 ] | [ 3 ] ]\n"
                                                                "{\"a\": [1, 2, 3], \"b\": [3]}")
    , ("sets compare records by value",          compilesToJSON "import std/array\nlet g : Document =\n  r = array/intersect [ (a = 1) | (b = 2) ] [ (a = 1) ]\n"
                                                                "{\"r\": [{\"a\": 1}]}")
    , ("set operations take a fn",               compilesToJSON "import std/array\nlet g : Document =\n  r = map [ [ 1 | 2 ] | [ 2 | 3 ] ] (fn s => array/setminus s [ 2 ])\n"
                                                                "{\"r\": [[1], [3]]}")
    , ("a set must be an Array",                 failsWith "role = ArgumentOf (Primitive \"union\") 2"
                                                           "import std/array\nlet g : Document =\n  r = array/union [ 1 ] 2\n")
    , ("a set cannot hold a function",           failsWith "expectedRefinement = \"Array Data\""
                                                           "import std/array\nlet g : Document =\n  r = array/union [ (fn x => x) ] [ ]\n")

      -- distinct, the set operations, min and max conserve their elements' refinements, a, which
      -- is value where it is checked and never a name of the program
    , ("a built-in's variable is never the program's", compilesToJSON "import std/array\nlet g : Document =\n  m = min [ 3 | 1 | 2 ]\n  d = array/distinct [ 1 | 1 | 2 ]\n  where a = 5\n"
                                                                      "{\"m\": 1, \"d\": [1, 2]}")
    , ("erased where it is checked",              failsWith "expectedRefinement = \"Array Number\""
                                                            "let g : Document =\n  m = min [ 1 | \"x\" ]\n")
    , ("its signature conserving",                withTests 1 . property $
                                                  fmap signatureResult (Map.lookup "min" builtinSignatures) === Just (R.Named (R.RDefined "a")))
    , ("subset is true when all are in the other", compilesToJSON "import std/array\nlet g : Document =\n  a = array/subset [ 1 | 2 ] [ 2 | 3 | 1 ]\n  b = array/subset [ 1 | 4 ] [ 1 | 2 ]\n  c = array/subset [ ] [ 1 ]\n  d = array/subset [ 1 | 1 ] [ 1 ]\n"
                                                                  "{\"a\": true, \"b\": false, \"c\": true, \"d\": true}")
    , ("subset compares records by value",       compilesToJSON "import std/array\nlet g : Document =\n  r = array/subset [ (a = 1) ] [ (b = 2) | (a = 1) ]\n"
                                                                "{\"r\": true}")
    , ("subset takes two Arrays",                failsWith "nameOfFunc = \"array/subset\""
                                                           "import std/array\nlet g : Document =\n  r = array/subset [ 1 ] [ 1 ] [ 1 ]\n")
    , ("unions joins an Array of Arrays",        compilesToJSON "import std/array\nlet g : Document =\n  a = array/unions [ [ 1 | 2 ] | [ 2 | 3 ] | [ 4 ] ]\n  b = array/unions [ ]\n"
                                                                "{\"a\": [1, 2, 3, 4], \"b\": []}")
    , ("intersections of an Array of Arrays",    compilesToJSON "import std/array\nlet g : Document =\n  r = array/intersections [ [ 1 | 2 | 3 ] | [ 2 | 3 ] | [ 3 | 2 ] ]\n"
                                                                "{\"r\": [2, 3]}")
    , ("unions of computed sets",                compilesToJSON "import std/array\nlet g : Document =\n  r = array/unions (map [ (k = [ 1 ]) | (k = [ 1 | 2 ]) ] (fn r => image r k))\n"
                                                                "{\"r\": [1, 2]}")
    , ("intersections of nothing is an error",   failsWith "at least one Array to intersect"
                                                           "import std/array\nlet g : Document =\n  r = array/intersections [ ]\n")
    , ("unions needs an Array of Arrays",        failsWith "role = ArgumentOf (Primitive \"unions\") 1"
                                                           "import std/array\nlet g : Document =\n  r = array/unions 5\n")
    , ("each must be an Array",                  failsWith "role = ArgumentOf (Primitive \"unions\") 1"
                                                           "import std/array\nlet g : Document =\n  r = array/unions [ [ 1 ] | 2 ]\n")
    ]


-- A case branch can be headed by a condition, (when cond), as well as by a pattern, a
-- literal or a comparison guard. A condition must be a Boolean; true takes the branch.
conditions :: Group
conditions = Group "Case: conditions"
    [ ("when takes a branch when true",          compilesToJSON "let g : Document =\n  r = 1 | When (false) = \"a\"\n        | When (1 == 1) = \"b\"\n        | otherwise = \"c\"\n"
                                                                "{\"r\": \"b\"}")
    , ("when can use other values",              compilesToJSON "let g : Document =\n  r = 5\n        | When Strict = \"strict\"\n        | otherwise = \"lenient\"\n  where strict = true\n"
                                                                "{\"r\": \"strict\"}")
    , ("when takes and and or",                  compilesToJSON "let g : Document =\n  r = 5\n        | When (And (Gt 5 1) (Lt 5 9)) = \"in\"\n        | otherwise = \"out\"\n"
                                                                "{\"r\": \"in\"}")
    , ("when sits beside patterns and literals", compilesToJSON "let g : Document =\n  r = (k = 1) | 2 = \"two\"\n              | When (false) = \"no\"\n              | Record k -> ?v .. = v\n              | otherwise = \"other\"\n"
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

      -- satisfies asks a property; in a branch head, of the case's target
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
    [ ("a where binding shadows a built-in",     compilesToJSON "let g : Document =\n  r = array 1\n  where array = fn x => x + 1\n"
                                                                   "{\"r\": 2}")
    , ("as does a bound map, which is called",      compilesToJSON "let g : Document =\n  r = map 1\n  where map = fn x => x\n"
                                                                   "{\"r\": 1}")
    , ("a let, throughout its module",           compilesToJSON "let array x = x + 1\nlet g : Document =\n  r = array 1\n"
                                                                   "{\"r\": 2}")
    , ("with a warning, as for a built-in",         warnsWith "or a special form replaces it throughout the file"
                                                              "let array x = x + 1\nlet g : Document =\n  r = [ 1 ]\n")
    , ("and its calls have its arity",           failsWith "IncorrectArity"
                                                              "let array x = x\nlet h = array 1 2\nlet g : Document =\n  r = 1\n")
    , ("a binding, whose value is no function",     failsWith "'image' is also a special form, which a binding of the same name shadows"
                                                              "let g : Document =\n  r = image \"a\" 1\n  where image = \"x\"\n")
    , ("only where the binding is",                 compilesToJSON "let g : Document =\n  a = array\n      where array = 1\n  b = [ 1 | 2 ]\n"
                                                                   "{\"a\": 1, \"b\": [1, 2]}")
    , ("an inlay is shadowed too",                  compilesToJSON "let g : Document =\n  r = [ inlay 1 | 2 ]\n  where inlay = fn x => x\n"
                                                                   "{\"r\": [1, 2]}")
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
    , ("gap 17 (fixed): a URI's empty root path is dropped", fixedGap $ compilesToJSON "let g : Document =\n  u = \"https://a.org/\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org\"}")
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
    , ("gap 24 (fixed): #date accepts a year of fewer than four digits", fixedGap $ compilesToJSON "let g : Document =\n  d = \"81-01-01T00:00:00Z\" :: Date\n"
                                                                                "{\"d\": \"81-01-01T00:00:00Z\"}")
    , ("gap 25: warning codes collide across categories", withTests 1 . property $
                                                    map smartWarningCode [ Lint (UnanchoredLiteral "a" "b")
                                                                         , Semantic (ElidedPropertyAssign "k" "define")
                                                                         , Vocab (UnboundTypeReference "T" "r") ]
                                                    === ["WRN0000", "WRN0000", "WRN0000"])
    , ("gap 26: an unknown export is a lexical error", importsFailAt "SYN0000" ("inline-test", 1, 8) ["The module exports 'f', but defines no function by that name"] []
                                                                    "export f\nlet g : Document =\n  r = 1\n")
    , ("gap 31: a key cannot hold a '.'",            importsFailAt "SYN0000" ("inline-test", 2, 5) ["unexpected ':'"] []
                                                                     "let g : Document =\n  ex:a.b = 1\n  y = 2\n")
    , ("gap 31: nor a '/'",                          importsFailAt "SYN0000" ("inline-test", 2, 5) ["unexpected ':'"] []
                                                                     "let g : Document =\n  ex:a/b = 1\n  y = 2\n")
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
    , ("gap 46 (fixed): an unknown top-level form is named by its Haskell constructor", fixedGap $ importsFailAt "SYN0000" ("inline-test", 1, 2) ["Invalid top-level keyword: Symbol"] []
                                                                   "(foo f () 1)\n(document g (:r 1))")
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
    , ("gap 64 (fixed): a unit of a negative amount is no duration", fixedGap $ compilesToJSON "let g : Document =\n  r = days (0 - 2)\n"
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
