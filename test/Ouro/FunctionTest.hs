{-# LANGUAGE GADTs #-}

module Ouro.FunctionTest
( destructuring
, documentation
, expressionBodies
, mapping
, placeholders
, plainNames
, signatures
, threading
, adjoining
, constants
, properties
, assertions
) where

import qualified Data.Map.Strict             as Map
import           Data.Ouro.Lisp.Lexer        (tokenize)
import qualified Data.Ouro.Lisp.Module.Types as M
import           Data.Ouro.Lisp.Parser       (parseModule)
import qualified Data.Text                   as T
import           Hedgehog
import           MLUtils                     (compilesLike, compilesToJSON,
                                              compilesWithoutWarnings,
                                              failsToCompile, failsWith,
                                              failsWithout, importsFailAt,
                                              warnsWith)
import qualified Utils                       as Lisp


-- A function body is exactly one expression: its result, written exactly as it would be
-- anywhere else. Private values are bound around it with let.
expressionBodies :: Group
expressionBodies = Group "Functions: a body is one result expression"
    [ ("a literal result",                        compilesLike "let getty = \"http://vocab.getty.edu/aat/\"\nlet g : Document =\n  u = getty\n"
                                                               "let g : Document =\n  u = \"http://vocab.getty.edu/aat/\"\n")
    , ("a call's result",                         compilesLike "let add_one n = 1 + n\nlet g : Document =\n  r = add_one 1\n"
                                                               "let g : Document =\n  r = 2\n")
    , ("an array of one",                         compilesLike "let one = [ \"lit\" ]\nlet g : Document =\n  r = one\n"
                                                               "let g : Document =\n  r = [ \"lit\" ]\n")
    , ("an array",                                compilesLike "let ids = [ 1 | 2 | 3 ]\nlet g : Document =\n  r = ids\n"
                                                               "let g : Document =\n  r = [ 1 | 2 | 3 ]\n")
    , ("a record",                                compilesLike "let person who =\n  type   = \"Person\"\n  _label = who\nlet g : Document =\n  r = person \"Manet\"\n"
                                                               "let g : Document =\n  r =\n    type   = \"Person\"\n    _label = \"Manet\"\n")
    , ("a let around a record",                   Lisp.compilesLike (T.unlines
                                                                 [ "(define/procedure node! (x)"
                                                                 , "  (let ($next (+ x 1))"
                                                                 , "    (:value next)))"
                                                                 , "(document g (:r (node! 1)))" ])
                                                               "(document g (:r (:value 2)))")
    , ("a let around a primitive",               compilesLike "let twice_next x =\n  next * 2\n  where next = x + 1\nlet g : Document =\n  r = twice_next 1\n"
                                                               "let g : Document =\n  r = 4\n")
    , ("a let-bound fn in the body",             Lisp.compilesLike "(define/procedure outer! () (let ($inner (fn () 7)) (inner))) (document g (:r (outer!)))"
                                                               "(document g (:r 7))")

    -- The old forms are errors
    , ("a spliced record body is an error",       Lisp.failsToCompile "(define/procedure person! (who) :type \"Person\" :_label who) (document g (:r (person! \"Manet\")))")
    , ("return is no longer a special form",      Lisp.failsToCompile "(define/procedure id! (x) (return x)) (document g (:r (id! 1)))")
    , ("two result expressions are an error",     Lisp.failsToCompile "(define/procedure two! () 1 2) (document g (:r (two!)))")
    , ("a define in a body is an unbound call",   Lisp.failsToCompile "(define/procedure none! () (define :a 1)) (document g (:r (none!)))")
    ]


-- Function names are plain symbols, sharing one namespace with values: whichever
-- binding is innermost wins. A trailing '!' is still allowed, but no longer required.
plainNames :: Group
plainNames = Group "Functions: names are plain symbols, in one namespace"
    [ ("a function with a plain name",             compilesLike "let twice x = 2 * x\nlet g : Document =\n  r = twice 2\n"
                                                                "let g : Document =\n  r = 4\n")
    , ("a constant with a plain name",             compilesLike "let getty = \"http://vocab.getty.edu/aat/\"\nlet g : Document =\n  u = getty\n"
                                                                "let g : Document =\n  u = \"http://vocab.getty.edu/aat/\"\n")
    , ("a local function with a plain name",       Lisp.compilesLike "(define/procedure outer () (let ($inner (fn () 7)) (inner))) (document g (:r (outer)))"
                                                                "(document g (:r 7))")
    , ("functions passed as values",               compilesLike "let apply_to f x = f x\nlet inc n = n + 1\nlet g : Document =\n  r = apply_to inc 1\n"
                                                                "let g : Document =\n  r = 2\n")
    , ("a key never shadows a function",           compilesToJSON "let label = \"function\"\nlet g : Document =\n  label = \"value\"\n  r     = label\n"
                                                                "{\"label\": \"value\", \"r\": \"function\"}")

    -- Compiles today, and must keep compiling
    , ("a trailing ! is still allowed",            compilesLike "let legacy = 1\nlet g : Document =\n  r = legacy\n"
                                                                "let g : Document =\n  r = 1\n")

    -- Checked by message: today every program here already fails, but for another reason
    , ("a let value shadows a top-level function", compilesLike "let label = \"function\"\nlet g : Document =\n  r = label\n  where label = \"value\"\n"
                                                                "let g : Document =\n  r = \"value\"\n")
    , ("a function defined twice",                 failsWith "defined more than once"
                                                             "let f = 1\nlet f = 2\nlet g : Document =\n  r = f\n")
    , ("a function named after a special form shadows it", compilesToJSON "let get x = x\nlet g : Document =\n  r = get 1\n"
                                                             "{\"r\": 1}")
    , ("calling a value that shadows a function",  Lisp.failsWith "not a function"
                                                             "(define/procedure label () \"function\") (document g (let ($label \"value\") (:r (label))))")

      -- A define/procedure may take a built-in's name, and replaces it everywhere, with a warning
    , ("a defn named after a built-in warns",      warnsWith "The procedure 'eq' replaces ouro/prelude's 'eq'"
                                                             "let eq a b = true\nlet g : Document =\n  r = 1 == 2\n")
    , ("= is a name like any other, not eq",       Lisp.compilesToJSON "(define/procedure = (a b) true) (document g (:r (= 1 2) :s (eq 1 2)))"
                                                                  "{\"r\": true, \"s\": false}")
    , ("it replaces calls",                        compilesToJSON "let eq a b = true\nlet g : Document =\n  r = 1 == 2\n"
                                                                  "{\"r\": true}")
      -- A comparison heading a branch asks it, as a relation, which a procedure is not
    , ("and a branch asking it is refused",        failsWith "'Eq' is a function, not a refinement"
                                                              "let eq a b = true\nlet g : Document =\n  s = 1\n        | Eq 2 = \"guard\"\n        | otherwise = \"no\"\n")
    , ("other names do not warn",                  compilesWithoutWarnings "let mine a b = true\nlet g : Document =\n  r = mine 1 2\n")

      -- Functions and graphs are named in kebab-case, with a warning otherwise
    , ("a camelCase defn warns",                   warnsWith "Perhaps rename it 'make-place'"
                                                             "let makePlace = 1\nlet g : Document =\n  r = makePlace\n")
    , ("so does a snake_case one",                 Lisp.warnsWith "Perhaps rename it 'make-place'"
                                                             "(define/procedure make_place () 1) (document g (:r (make_place)))")
    , ("and a document",                              warnsWith "The document 'myGraph' is not named in kebab-case"
                                                             "let g : Document =\n  r = 1\nlet myGraph : Document =\n  r = 2\n")
    , ("keys and local bindings are exempt",       compilesWithoutWarnings "let g : Document =\n  _label = \"x\"\n  myKey  = myValue\n  where myValue = 1\n")
    ]


-- A signature's types are built-in properties in a function's header: one between the
-- name and the parameters for the result, and one before a parameter for that one. A
-- property checks (and converts to #uri or #date) exactly as it would anywhere else. An
-- argument is checked where the call is written, and the result where the body is.
signatures :: Group
signatures = Group "Functions: signatures are properties in the header"
    [ ("a typed defn",                            compilesToJSON "let node (id : Uri) type : Record =\n  id   = id\n  type = type\nlet g : Document =\n  r = node \"https://a.org/x\" \"Type\"\n"
                                                                 "{\"r\": {\"id\": \"https://a.org/x\", \"type\": \"Type\"}}")
    , ("a typed fn",                              Lisp.compilesToJSON "(document g (let ($double (fn #number (#number n) (* n 2))) (:r (double 21))))"
                                                                 "{\"r\": 42}")
    , ("an untyped parameter beside a typed one", compilesToJSON "let pair (a : Number) b = [ a | b ]\nlet g : Document =\n  r = pair 1 \"two\"\n"
                                                                 "{\"r\": [1, \"two\"]}")
    , ("a typed parameter converts to a date",    compilesToJSON "let year_end (d : Date) : Date = d + thru (years 1)\nlet g : Document =\n  r = year_end \"2020-01-01T00:00:00Z\"\n"
                                                                 "{\"r\": \"2021-12-31T23:59:59Z\"}")
    , ("#record and #array in a signature",       compilesToJSON "let wrap (r : Record) : Array = [ r ]\nlet g : Document =\n  r = wrap (a = 1)\n"
                                                                 "{\"r\": [{\"a\": 1}]}")
    , ("#function in a signature",                compilesToJSON "let apply (f : Function) x : Number = f x\nlet g : Document =\n  r = apply (fn n => n + 1) 1\n"
                                                                 "{\"r\": 2}")
    , ("#record and #array are properties anywhere", compilesToJSON "let g : Document =\n  r = (a = 1) :: Record\n  s = [ 1 | 2 ] :: Array\n"
                                                                 "{\"r\": {\"a\": 1}, \"s\": [1, 2]}")

    -- Mismatches, checked by message and by where they are reported
    , ("an argument of the wrong type",           failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "let double (n : Number) = n * 2\nlet g : Document =\n  r = double \"x\"\n")
    , ("it is reported at the argument",          Lisp.failsWith "line 1, col 71"
                                                            "(define/procedure double (#number n) (* n 2)) (document g (:r (double \"x\")))")
    , ("an unused argument is still checked",     failsWith "expectedRefinement = \"Number\""
                                                            "let second (a : Number) b = b\nlet g : Document =\n  r = second \"x\" 2\n")
    , ("a result of the wrong type",              failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "let label who : Number = who + \"!\"\nlet g : Document =\n  r = label \"a\"\n")
    , ("it is reported at the body",              Lisp.failsWith "line 1, col 39"
                                                            "(define/procedure label #number (who) (+ who \"!\")) (document g (:r (label \"a\")))")
    , ("a fn result of the wrong type",           Lisp.failsWith "expectedRefinement = \"Text\""
                                                            "(document g (let ($f (fn #string (n) n)) (:r (f 1))))")
    , ("a value that is not a function",          failsWith "expectedRefinement = \"Function\""
                                                            "let apply (f : Function) x = f x\nlet g : Document =\n  r = apply 1 2\n")
    , ("a type needs a parameter after it",       Lisp.failsWith "written in a binder"
                                                            "(define/procedure f (#number) 1) (document g (:r (f)))")

    -- A return type says what the result is, so a typed one-value array is not a mistake
    , ("⊢ array silences the one-value warning",  Lisp.compilesWithoutWarnings "(define/constant f ⊢ array (\"x\")) (document g (:r (f) :s (let ($h (fn ⊢ array () (\"y\"))) (h))))")

      -- A binder, <n ⊢ number>, types a parameter, and ⊢ after the name the result: the same
      -- signatures, the requirement a refinement's name
    , ("a binder types a parameter",              compilesToJSON "let node (id : Uri) type : Record =\n  id   = id\n  type = type\nlet g : Document =\n  r = node \"https://a.org/x\" \"Type\"\n"
                                                                 "{\"r\": {\"id\": \"https://a.org/x\", \"type\": \"Type\"}}")
    , ("and converts as a tag does",              compilesToJSON "let year_end (d : Date) : Date = d + thru (years 1)\nlet g : Document =\n  r = year_end \"2020-01-01T00:00:00Z\"\n"
                                                                 "{\"r\": \"2021-12-31T23:59:59Z\"}")
    , ("a pattern binder",                        Lisp.compilesToJSON "(define/procedure first-of (<(?a ?b) ⊢ array>) a) (document g (:r (first-of (1 2))))"
                                                                 "{\"r\": 1}")
    , ("a binder in a fn, and its return type",   Lisp.compilesToJSON "(document g (let ($double (fn ⊢ number (<n ⊢ number>) (* n 2))) (:r (double 21))))"
                                                                 "{\"r\": 42}")
    , ("a constant's return type",                compilesToJSON "let c : Text = \"a\"\nlet g : Document =\n  r = c\n"
                                                                 "{\"r\": \"a\"}")
    , ("old and new together",                    compilesToJSON "let pair (a : Number) (b : Text) = [ a | b ]\nlet g : Document =\n  r = pair 1 \"two\"\n"
                                                                 "{\"r\": [1, \"two\"]}")
    , ("a binder's argument is checked",          failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "let double (n : Number) = n * 2\nlet g : Document =\n  r = double \"x\"\n")
    , ("at the argument",                         failsWith "line 3, col 14"
                                                            "let double (n : Number) = n * 2\nlet g : Document =\n  r = double \"x\"\n")
    , ("and ⊢'s result",                          failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "let label who : Number = who + \"!\"\nlet g : Document =\n  r = label \"a\"\n")
    , ("a fn's ⊢ result",                         Lisp.failsWith "expectedRefinement = \"Text\""
                                                            "(document g (let ($f (fn ⊢ text (n) n)) (:r (f 1))))")
    , ("a binder asserts, so ∈ is no binder",     Lisp.failsWith "A parameter's binder is a name or a pattern, then"
                                                            "(define/procedure f (<n ∈ number>) n) (document g (:r (f 1)))")
    , ("nor is a chain",                          Lisp.failsWith "A parameter's binder is a name or a pattern, then"
                                                            "(define/procedure f (<n ⊢ number ⊢ number>) n) (document g (:r (f 1)))")
    , ("a requirement is a type",                 Lisp.failsWith "A type is a refinement's name"
                                                            "(define/procedure f (<n ⊢ (array)>) n) (document g (:r (f 1)))")
    , ("as a return type's is",                   Lisp.failsWith "A type is a refinement's name"
                                                            "(define/procedure f ⊢ (make array) (n) n) (document g (:r (f 1)))")
    , ("a value is a return type, its singleton", failsWith "role = ResultOf (Defined \"f\")"
                                                            "let f n : 1 = n\nlet g : Document =\n  a = f 1\n  b = f 2\n")
    , ("a constant of ⊢ text still warns",      Lisp.warnsWith "The procedure 'c' takes no parameters"
                                                            "(define/procedure c ⊢ text () \"a\") (document g (:r c))")
    ]


-- A call with '?' holes among its arguments is a function of its holes. Each '?' is a new
-- parameter, a named hole '?n' is one parameter however often it is written, and a hole
-- belongs to the call it is an argument of.
placeholders :: Group
placeholders = Group "Functions: a call with holes is a function of them"
    [ ("a call with a hole is a function",        Lisp.compilesToJSON "(document g (let ($inc (+ ? 1)) (:r (inc 41))))"
                                                                 "{\"r\": 42}")
    , ("a hole can stand for any argument",       Lisp.compilesToJSON "(define/procedure node (id type) (:id id :type type)) (document g (let ($typed (node ? \"Type\")) (:r (typed \"x\"))))"
                                                                 "{\"r\": {\"id\": \"x\", \"type\": \"Type\"}}")
    , ("each ? is a parameter, in order",         Lisp.compilesToJSON "(document g (let ($sub (- ? ?)) (:r (sub 10 3))))"
                                                                 "{\"r\": 7}")
    , ("a named hole is one parameter",           Lisp.compilesToJSON "(document g (let ($sq (* ?n ?n)) (:r (sq 7))))"
                                                                 "{\"r\": 49}")
    , ("parameters follow first appearance",      Lisp.compilesToJSON "(document g (let ($f (array ?a ?b ?a)) (:r (f 1 10))))"
                                                                 "{\"r\": [1, 10, 1]}")
    , ("an operator takes a hole for either operand", Lisp.compilesToJSON "(document g (let ($f (+ ? 1) $g (- 10 ?)) (:r (f 10) :s (g 3))))"
                                                                 "{\"r\": 11, \"s\": 7}")
    , ("special forms take holes",                Lisp.compilesToJSON "(document g (let ($second (get ? 1) $a (get ? a)) (:r (second (10 20)) :s (a (:a 5)))))"
                                                                 "{\"r\": 20, \"s\": 5}")
    , ("insert, replace-at and array take holes",  Lisp.compilesToJSON "(document g (let ($ins (insert (1 2) 0 ?) $rep (replace-at (1 2) 0 ?) $pair (array ? ?)) (:r (ins 0) :s (rep 9) :t (pair 1 2))))"
                                                                 "{\"r\": [0, 1, 2], \"s\": [9, 2], \"t\": [1, 2]}")
    , ("a placeholder is a value",                Lisp.compilesToJSON "(define/procedure apply (f x) (f x)) (document g (:r (apply (+ ? 1) 1)))"
                                                                 "{\"r\": 2}")
    , ("a placeholder closes over its scope",     Lisp.compilesToJSON "(define/procedure adder (n) (+ ? n)) (document g (let ($add10 (adder 10)) (:r (add10 5))))"
                                                                 "{\"r\": 15}")
    , ("a case body can be a placeholder",        Lisp.compilesToJSON "(document g (:r (case (1 2) ((?a ?b) (let ($add (+ ? b)) (add a))) (otherwise 0))))"
                                                                 "{\"r\": 3}")

    -- A typed hole is a typed parameter: it converts, and a mismatch is reported at the call
    , ("a typed hole converts",                   Lisp.compilesToJSON "(document g (let ($y (+ #date ? (years 1))) (:r (y \"2020-01-01T00:00:00Z\"))))"
                                                                 "{\"r\": \"2021-01-01T00:00:00Z\"}")
    , ("a named hole is typed where it is written", Lisp.compilesToJSON "(document g (let ($f (+ #number ?x ?x)) (:r (f 2))))"
                                                                 "{\"r\": 4}")
    , ("a typed hole is checked at the call",     Lisp.failsWith "line 1, col 105"
                                                            "(define/procedure node (id type) (:id id :type type)) (document g (let ($n (node #number ? \"T\")) (:r (n \"x\"))))")
    , ("an untyped hole is checked at the hole",  Lisp.failsWith "line 1, col 76"
                                                            "(define/procedure double (#number n) (* n 2)) (document g (let ($d (double ?)) (:r (d \"x\"))))")

    -- Errors
    , ("a hole belongs to the innermost call",    Lisp.failsWith "role = ArgumentOf (Primitive \"*\") 2"
                                                            "(define/procedure apply (f x) (f x)) (document g (:r (apply (* 2 (+ ? 1)) 3)))")
    , ("it takes one argument per parameter",     Lisp.failsWith "IncorrectArity"
                                                            "(document g (let ($inc (+ ? 1)) (:r (inc 1 2))))")
    , ("a hole outside a call is an error",       Lisp.failsWith "can only be written as an argument of a call"
                                                            "(document g (:r (1 ?)))")
    , ("a hole as a let's value is an error",     Lisp.failsWith "can only be written as an argument of a call"
                                                            "(document g (let ($b ?) (:r b)))")
    , ("a hole in a record argument is an error", Lisp.failsWith "can only be written as an argument of a call"
                                                            "(define/procedure f (x) x) (document g (:r (f (:a ?))))")
    , ("a rest hole belongs in a pattern",        Lisp.failsWith "can only be written in a pattern"
                                                            "(document g (:r (+ ?..xs 1)))")
    ]


-- (map f array) calls f on each element of an Array. Each call is an ordinary call, so
-- arity, signatures and the recursion check apply as they do anywhere else.
mapping :: Group
mapping = Group "Functions: map calls a function on each element"
    [ ("map with a placeholder",                  Lisp.compilesToJSON "(document g (:r (map (1 2 3) (+ ? 1))))"
                                                                 "{\"r\": [2, 3, 4]}")
    , ("map with a defn",                         compilesToJSON "let label who =\n  _label = who\nlet g : Document =\n  r = map [ \"Manet\" | \"Proust\" ] label\n"
                                                                 "{\"r\": [{\"_label\": \"Manet\"}, {\"_label\": \"Proust\"}]}")
    , ("map with a fn over records",              compilesToJSON "let g : Document =\n  r = map [ (id = 1) | (id = 2) ] (fn r => get r id)\n"
                                                                 "{\"r\": [1, 2]}")
    , ("map with a built-in",                     Lisp.compilesToJSON "(document g (:r (map (map (1 2) years) (+ #date \"2020-01-01T00:00:00Z\" ?))))"
                                                                 "{\"r\": [\"2021-01-01T00:00:00Z\", \"2022-01-01T00:00:00Z\"]}")
    , ("map over an empty array",                 Lisp.compilesToJSON "(document g (:r (map () (+ ? 1)) :s (map #array-empty (+ ? 1))))"
                                                                 "{\"r\": [], \"s\": []}")
    , ("map with a hole is a function",           Lisp.compilesToJSON "(document g (let ($inc-all (map ? (+ ? 1))) (:r (inc-all (1 2)))))"
                                                                 "{\"r\": [2, 3]}")
    , ("map is only reserved as a function name", compilesToJSON "let g : Document =\n  map = map\n  r   = map\n  where map = 5\n"
                                                                 "{\"map\": 5, \"r\": 5}")

    -- Each element is checked by the function's signature, and reported at the Array
    , ("a typed parameter checks each element",   failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "let double (n : Number) = n * 2\nlet g : Document =\n  r = map [ 1 | \"x\" | 3 ] double\n")
    , ("it is reported at the array",             failsWith "line 3, col 11"
                                                            "let double (n : Number) = n * 2\nlet g : Document =\n  r = map [ 1 | \"x\" | 3 ] double\n")
    , ("a result is checked by the return type",  Lisp.failsWith "expectedRefinement = \"Number\""
                                                            "(document g (:r (map (\"a\") (fn #number (n) (+ n \"!\")))))")

    -- Errors
    , ("the function takes one argument",         failsWith "IncorrectArity"
                                                            "let g : Document =\n  r = map [ 1 | 2 ] (fn a b => a)\n")
    , ("map needs a function",                    failsWith "a function to map with"
                                                            "let g : Document =\n  r = map [ 1 | 2 ] 1\n")
    , ("map needs an array",                      Lisp.failsWith "an Array to map over"
                                                            "(document g (:r (map 5 (+ ? 1))))")
    , ("a record is not an array",                Lisp.failsWith "an Array to map over"
                                                            "(document g (:r (map (:a 1) (+ ? 1))))")
    , ("map takes an array and a function",       Lisp.failsWith "map is written map xs f"
                                                            "(document g (:r (map (+ ? 1))))")
    , ("map can name a function, which shadows it", compilesToJSON "let map x = x\nlet g : Document =\n  r = map 1\n"
                                                            "{\"r\": 1}")
    , ("a function maps itself until an element is no Array", failsWith "an Array to map over"
                                                            "let f x = map x f\nlet g : Document =\n  r = f [ 1 ]\n")
    ]


-- A parameter can be a pattern, written as a case pattern is. It takes one argument, which
-- is matched when the function is called, and its holes are bound around the body.
destructuring :: Group
destructuring = Group "Functions: a parameter can be a pattern"
    [ ("an array pattern parameter",              Lisp.compilesToJSON "(document g (let ($swap (fn ((?a ?b)) (array b a))) (:r (swap (1 2)))))"
                                                                 "{\"r\": [2, 1]}")
    , ("a record pattern parameter",              Lisp.compilesToJSON "(define/procedure label-of ((:_label ?l)) l) (document g (:r (label-of (:type \"Type\" :_label \"Beauty\"))))"
                                                                 "{\"r\": \"Beauty\"}")
    , ("a rest hole in a parameter",              Lisp.compilesToJSON "(document g (let ($tail (fn ((?h ?..t)) t)) (:r (tail (1 2 3)))))"
                                                                 "{\"r\": [2, 3]}")
      -- A head before the rest hole makes a parameter that takes at least one element, as a
      -- null result needs at least one source; the whole is rebuilt with ∪, as a set
    , ("so a parameter can take at least one element", Lisp.failsWith "expectedType = \"an array of 1 or more elements\""
                                                            "(define/procedure sources (#string s (?first ?..rest)) s) (document g (:r (sources \"a\" ())))")
    , ("and is rebuilt with ∪",                   Lisp.compilesToJSON "(define/procedure sources ((?first ?..rest)) (∪ (array first) rest)) (document g (:a (sources (1)) :b (sources (1 2 3)) :c (sources (1 2 1))))"
                                                                 "{\"a\": [1], \"b\": [1, 2, 3], \"c\": [1, 2]}")
    , ("a literal in a pattern is compared",      Lisp.compilesToJSON "(document g (let ($f (fn ((\"Person\" ?l)) l)) (:r (f (\"Person\" \"Manet\")))))"
                                                                 "{\"r\": \"Manet\"}")
    , ("a pattern beside a named parameter",      Lisp.compilesToJSON "(define/procedure sum (base (?a ?b)) (+ base (+ a b))) (document g (:r (sum 1 (2 3))))"
                                                                 "{\"r\": 6}")
    , ("a property before a pattern",             Lisp.compilesToJSON "(document g (let ($f (fn (#array (?a ?b)) (+ a b))) (:r (f (1 2)))))"
                                                                 "{\"r\": 3}")
    , ("map with a pattern parameter",            Lisp.compilesToJSON "(document g (:r (map ((\"allan\" \"Scott Allan\") (\"beeny\" \"Emily Beeny\")) (fn ((?slug ?label)) (:id slug :_label label)))))"
                                                                 "{\"r\": [{\"id\": \"allan\", \"_label\": \"Scott Allan\"}, {\"id\": \"beeny\", \"_label\": \"Emily Beeny\"}]}")
    , ("a defn's pattern is desugared",           Lisp.compilesToJSON "(define/procedure f (((let ($n 6) n) ?x)) x) (document g (:r (f (6 1))))"
                                                                 "{\"r\": 1}")
    , ("as a fn's pattern is",                    Lisp.compilesToJSON "(document g (let ($f (fn (((let ($n 6) n) ?x)) x)) (:r (f (6 1)))))"
                                                                 "{\"r\": 1}")

    -- A pattern's values are evaluated where the function is defined, not among its parameters
    , ("a defn's pattern sees the module",        Lisp.compilesToJSON "(define/procedure kind () \"Type\") (define/procedure label-of ((:type (kind) :_label ?l)) l) (document g (:r (label-of (:type \"Type\" :_label \"Beauty\"))))"
                                                                 "{\"r\": \"Beauty\"}")
    , ("a fn's pattern sees its scope",           Lisp.compilesToJSON "(document g (let ($k \"Type\" $f (fn ((:type k :_label ?l)) l)) (:r (f (:type \"Type\" :_label \"Beauty\")))))"
                                                                 "{\"r\": \"Beauty\"}")
    , ("but not the other parameters",            Lisp.failsWith "variableName = \"kind\""
                                                            "(define/procedure label-if (kind (:type kind :_label ?l)) l) (document g (:r (label-if \"Type\" (:type \"Type\" :_label \"Beauty\"))))")
    , ("a pattern cannot call its own function",  Lisp.failsWith "a recursive function call"
                                                            "(define/procedure f (((f 1) ?x)) x) (document g (:r (f (1 2))))")

    -- A pattern is one parameter, matched at the call, and a mismatch is reported at the argument
    , ("a pattern takes one argument",            Lisp.failsWith "IncorrectArity"
                                                            "(document g (let ($f (fn ((?a ?b)) a)) (:r (f 1 2))))")
    , ("an unused pattern is still matched",      Lisp.failsWith "expectedType = \"an array\""
                                                            "(document g (let ($f (fn ((?a ?b)) 1)) (:r (f 5))))")
      -- A fn's pattern parameter is the Lisp's, going with it
    , ("it is reported at the argument",          Lisp.failsWith "line 1, col 47"
                                                            "(document g (let ($f (fn ((?a ?b)) 1)) (:r (f 5))))")
    , ("in map it is reported at the array",      Lisp.failsWith "line 1, col 22"
                                                            "(document g (:r (map ((1 2) (3)) (fn ((?a ?b)) a))))")

    -- A mismatch says what the pattern needs and where: a missing key as a path's, with the keys there
    , ("a missing key is named, with the keys there", Lisp.failsWith "MissingPathKey {missingKey = \"_label\", availableKeys = [\"name\"]}"
                                                            "(define/procedure label-of ((:_label ?l)) l) (document g (:r (label-of (make record :name \"x\"))))")
    , ("and where it is missing",                 Lisp.failsWith "which needs 'carried_out_by' at produced_by."
                                                            "(define/procedure maker-of ((:produced_by (:carried_out_by ?who))) who) (document g (:r (maker-of (make record :produced_by (make record :took_place_at \"x\")))))")
    , ("a value that is no record",               Lisp.failsWith "expectedType = \"a record\", actualType = \"a Number\""
                                                            "(define/procedure label-of ((:_label ?l)) l) (document g (:r (label-of 5)))")
    , ("an array of another length",              Lisp.failsWith "expectedType = \"an array of 2 elements\", actualType = \"an array of 3 elements\""
                                                            "(define/procedure first-of ((?a ?b)) a) (document g (:r (first-of (make array 1 2 3))))")
    , ("a value written in the pattern, and where", Lisp.failsWith "which needs \\\"Person\\\" at 0."
                                                            "(define/procedure person-label ((\"Person\" ?l)) l) (document g (:r (person-label (make array \"Group\" \"x\"))))")
    , ("the refinement is checked before the pattern", Lisp.failsWith "expectedRefinement = \"Record\""
                                                            "(document g (let ($f (fn (#record (?a ?b)) a)) (:r (f (1 2)))))")

    -- Errors, reported where the function is defined
    , ("a pattern must bind something",           Lisp.failsWith "binds nothing"
                                                            "(define/procedure f ((1 2)) 1) (document g (:r 1))")
    , ("a name is bound once",                    Lisp.failsWith "bound more than once"
                                                            "(define/procedure f (a a) a) (document g (:r (f 1 2)))")
    , ("a hole cannot reuse a parameter's name",  Lisp.failsWith "bound more than once"
                                                            "(document g (let ($f (fn (a (?a)) a)) (:r 1)))")
    , ("a hole in a call is a malformed pattern", Lisp.failsWith "MalformedPattern"
                                                            "(define/procedure f ((?a (g ?b))) a) (document g (:r (f (1 2))))")
    , ("placeholders leave parameters alone",     Lisp.failsWith "MalformedPattern"
                                                            "(document g (let ($f (fn ((g ?b)) b)) (:r (f 1))))")
    , ("a $name is not a parameter",              Lisp.failsWith "A fn is written"
                                                            "(document g (let ($f (fn ($x) x)) (:r (f 1))))")
    ]


-- (with base item ...) is base with items written over it, layered as an inlay is, and
-- (-> x step ...) threads a value through steps, each receiving the value before it. Both are
-- rewritten by Canon before evaluation.
threading :: Group
threading = Group "Functions: with and -> build a value step by step"
    [ ("with adds attribute pairs",               compilesToJSON (base <> "let g : Document =\n  r =\n    include base\n    _label = \"L\"\n")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"T\", \"_label\": \"L\"}}")
    , ("a written attribute pair wins",           compilesToJSON (base <> "let g : Document =\n  r =\n    include base\n    type = \"Mine\"\n")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"Mine\"}}")
    , ("with extends an array",                   Lisp.compilesToJSON "(document g (:r (with (1 2) 3 4)))"
                                                                 "{\"r\": [1, 2, 3, 4]}")
    , ("with nothing to add is the value",        Lisp.compilesToJSON (baseLisp <> "(document g (:r (with (base))))")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"T\"}}")
    , ("with adds a context as any pair, last",   compilesToJSON (base <> "let g : Document =\n  r =\n    include base\n    @context = \"https://a.org/c.json\"\n")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"T\", \"@context\": \"https://a.org/c.json\"}}")

    -- Each step receives the value as its first argument, or where a hole marks it
    , ("-> threads with",                         compilesToJSON (base <> "let g : Document =\n  r =\n    include base\n    type   = \"Mine\"\n    _label = \"L\"\n")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"Mine\", \"_label\": \"L\"}}")
    , ("a bare name is called with the value",    compilesToJSON "let wrap r = [ r ]\nlet g : Document =\n  r = 1 |> wrap\n"
                                                                 "{\"r\": [1]}")
    , ("the value goes first, or at the hole",    Lisp.compilesToJSON "(document g (:r (-> 1 (- 10 ?)) :s (-> 1 (- 10))))"
                                                                 "{\"r\": 9, \"s\": -9}")
    , ("a fn step is called with the value",      Lisp.compilesToJSON "(document g (:r (-> 1 (fn (x) (+ x 1)))))"
                                                                 "{\"r\": 2}")
    , ("(-> ? ...) is a function",                Lisp.compilesToJSON "(document g (let ($f (-> ? (+ 1) (* 2))) (:r (f 3))))"
                                                                 "{\"r\": 8}")
    , ("which can be mapped",                     Lisp.compilesToJSON "(document g (:r (map ((:a 1) (:a 2)) (-> ? (with :seen true)))))"
                                                                 "{\"r\": [{\"a\": 1, \"seen\": true}, {\"a\": 2, \"seen\": true}]}")
    , ("pipelines nest",                          compilesToJSON "let g : Document =\n  r = 1 |> (+) 1 |> ( * ) 10\n"
                                                                 "{\"r\": 20}")
    , ("special forms are steps too",             Lisp.compilesToJSON "(document g (:r (-> (:a 1) (get a)) :s (-> 5 (case ((gt 3) \"big\") (otherwise \"small\")))))"
                                                                 "{\"r\": 1, \"s\": \"big\"}")
    , ("a pipeline of no steps is its value",     compilesToJSON "let g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("a pipeline builds a Linked Art record",   Lisp.compilesToJSON ( "(import linked-art) "
                                                                <> "(define/procedure core (id type label) (:id #uri id :type type :_label label)) "
                                                                <> "(define/procedure aat (id label) (core (+ \"http://vocab.getty.edu/aat/\" id) \"Type\" label)) "
                                                                <> "(define/procedure classified (r t) (with r :classified_as (array t))) "
                                                                <> "(define/procedure named (r n) (with r :identified_by (array (:type \"Name\" :content n)))) "
                                                                <> "(document g (-> (core \"https://linked.art/example/place/amsterdam/1\" \"Place\" \"Amsterdam\") "
                                                                <> "(classified (aat \"300008389\" \"City\")) (named \"Amsterdam\") (linked-art/document)))" )
                                                                 ( "{\"@context\": \"https://linked.art/ns/v1/linked-art.json\", \"id\": \"https://linked.art/example/place/amsterdam/1\", \"type\": \"Place\", \"_label\": \"Amsterdam\", "
                                                                <> "\"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300008389\", \"type\": \"Type\", \"_label\": \"City\"}], "
                                                                <> "\"identified_by\": [{\"type\": \"Name\", \"content\": \"Amsterdam\"}]}" ))

    -- Errors
    , ("a step receives one value",               Lisp.failsWith "IncorrectArity"
                                                            "(document g (:r (-> 1 (+ ? ?))))")
    , ("a step that is not a function",           Lisp.failsWith "a function to call"
                                                            "(document g (:r (-> 1 (:a 2))))")
    , ("-> needs a value",                        Lisp.failsWith "-> is written (-> value step ...)"
                                                            "(document g (:r (->)))")
    , ("with needs a value",                      Lisp.failsWith "with is written (with value :key value ...)"
                                                            "(document g (:r (with)))")
    , ("with cannot be a function name",          Lisp.failsWith "'with' is read by its syntax before any name is bound"
                                                            "(define/procedure with (x) x) (document g (:r 1))")
    , ("-> cannot be a function name",            Lisp.failsWith "'->' is read by its syntax before any name is bound"
                                                            "(define/procedure -> (x) x) (document g (:r 1))")
    ]
    where
    base = "let base =\n  id   = \"1\"\n  type = \"T\"\n"
    baseLisp = "(define/procedure base () (:id \"1\" :type \"T\")) "


-- (adjoin base item ...) is with's dual: where with sets a key, adjoin adds to the key's set
-- of values, a value unless it is already there. Rewritten by Canon into %adjoin, which
-- decides by the evaluated base whether it adds attribute pairs to a record or elements to
-- an array.
adjoining :: Group
adjoining = Group "Functions: adjoin adds to a property's set of values"
    [ ("a key not there holds the value",         compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (t = \"X\") (k = 1)\n"
                                                                 "{\"r\": {\"t\": \"X\", \"k\": [1]}}")
    , ("a single value becomes a set",            compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (k = 1) (k = 2)\n"
                                                                 "{\"r\": {\"k\": [1, 2]}}")
    , ("a list adds its elements",                compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (k = [ 1 ]) (k = [ 2 | 3 ])\n"
                                                                 "{\"r\": {\"k\": [1, 2, 3]}}")
    , ("a value already there is not added",      compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (k = [ 1 | 2 ]) (k = 2)\n"
                                                                 "{\"r\": {\"k\": [1, 2]}}")
    , ("the values there are kept as they are",   compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (k = [ 1 | 1 ]) (k = [ 1 | 3 ])\n"
                                                                 "{\"r\": {\"k\": [1, 1, 3]}}")
    , ("a key keeps its place, a new one is last", compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (a = 1 k = 2 z = 3) (k = 4 new = 5)\n"
                                                                 "{\"r\": {\"a\": 1, \"k\": [2, 4], \"z\": 3, \"new\": [5]}}")
    , ("records are compared by value",           compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (k = [ (id = \"a\") ]) (k = (id = \"a\") k2 = 1)\n"
                                                                 "{\"r\": {\"k\": [{\"id\": \"a\"}], \"k2\": [1]}}")
    , ("an array adds elements not there",        compilesToJSON "let g : Document =\n  r = adjoin [ 1 | 2 ] 2 3\n"
                                                                 "{\"r\": [1, 2, 3]}")
    , ("an inlay's attribute pairs are adjoined", compilesToJSON "let g : Document =\n  r = adjoin (k = [ 1 ]) (inlay (k = 2 j = 3))\n"
                                                                 "{\"r\": {\"k\": [1, 2], \"j\": [3]}}")
    , ("a context is gathered, as any key's",     Lisp.compilesToJSON "(document g (adjoin (:k 1 :@context \"https://linked.art/ns/v1/linked-art.json\") :k 2 :@context \"https://e.org/c.json\"))"
                                                                 "{\"k\": [1, 2], \"@context\": [\"https://linked.art/ns/v1/linked-art.json\", \"https://e.org/c.json\"]}")
    , ("adjoin with nothing to add is the value", compilesToJSON "let g : Document =\n  r = adjoin (k = 1)\n"
                                                                 "{\"r\": {\"k\": 1}}")
    , ("adjoining twice is adjoining once",       compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (record/adjoin (k = 1) (k = 2)) (k = 2)\n"
                                                                 "{\"r\": {\"k\": [1, 2]}}")
    , ("with after adjoin sets the key",          compilesToJSON "import std/record\nlet g : Document =\n  r =\n    include record/adjoin (k = 1) (k = 2)\n    k = 3\n"
                                                                 "{\"r\": {\"k\": 3}}")
    , ("adjoin after with adds to it",            compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin ((k = 0) with k = 1) (k = 2)\n"
                                                                 "{\"r\": {\"k\": [1, 2]}}")

    -- A step, and a function by the placeholder rule
    , ("-> threads adjoin with with",             compilesToJSON "import std/record\nlet g : Document =\n  r = (t = \"X\") with _label = \"L\" |> record/adjoin (k = 1) |> record/adjoin (k = 1 k2 = 2)\n"
                                                                 "{\"r\": {\"t\": \"X\", \"_label\": \"L\", \"k\": [1], \"k2\": [2]}}")
    , ("(-> ? (adjoin ...)) can be mapped",       Lisp.compilesToJSON "(document g (:r (map ((:k 1) (:j 2)) (-> ? (adjoin :k 9)))))"
                                                                 "{\"r\": [{\"k\": [1, 9]}, {\"j\": 2, \"k\": [9]}]}")
      -- adjoin's loose pairs are the Lisp's, going with it: ML writes record/adjoin r (k = v)
    , ("a pipeline builds a Linked Art record",   Lisp.compilesToJSON ( "(define/procedure aat (id label) (:id #uri (+ \"http://vocab.getty.edu/aat/\" id) :type \"Type\" :_label label)) "
                                                                <> "(document g (-> (:id #uri \"https://linked.art/example/place/amsterdam/1\" :type \"Place\" :_label \"Amsterdam\") "
                                                                <> "(adjoin :classified_as (aat \"300008389\" \"City\")) "
                                                                <> "(adjoin :classified_as (array (aat \"300008389\" \"City\") (aat \"300008375\" \"Town\"))) "
                                                                <> "(adjoin :identified_by (:type \"Name\" :content \"Amsterdam\"))))" )
                                                                 ( "{\"id\": \"https://linked.art/example/place/amsterdam/1\", \"type\": \"Place\", \"_label\": \"Amsterdam\", "
                                                                <> "\"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300008389\", \"type\": \"Type\", \"_label\": \"City\"}, "
                                                                <> "{\"id\": \"http://vocab.getty.edu/aat/300008375\", \"type\": \"Type\", \"_label\": \"Town\"}], "
                                                                <> "\"identified_by\": [{\"type\": \"Name\", \"content\": \"Amsterdam\"}]}" ))

    -- Errors
    , ("an element cannot be adjoined to a record", failsWith "attribute pairs, written :key value, to adjoin to a Record"
                                                              "let g : Document =\n  r = adjoin (k = 1) 5\n")
    , ("attribute pairs cannot be adjoined to an array", Lisp.failsWith "elements to adjoin to an Array"
                                                                   "(document g (:r (adjoin (1 2) :k 5)))")
    , ("the base is a record or an array",        Lisp.failsWith "a Record or an Array to adjoin to"
                                                            "(document g (:r (adjoin 5 :k 1)))")
    , ("a function cannot be compared",           failsWith "values adjoin can compare"
                                                            "let g : Document =\n  r = len (adjoin [ (fn x => x) ] 1)\n")
    , ("an error in a value is reported",         Lisp.failsWith "a Number + a String"
                                                            "(document g (:r (adjoin (:k 1) :k (+ 1 \"a\"))))")
    , ("a key is written once, as in with",       Lisp.failsWith "The key 'k' is written twice"
                                                            "(document g (:r (adjoin (:k 1) :k 2 :k 3)))")
    , ("adjoin needs a value",                    Lisp.failsWith "adjoin is written (adjoin value :key value ...)"
                                                            "(document g (:r (adjoin)))")
    , ("adjoin cannot be a function name",        failsWith "'adjoin' is read by its syntax before any name is bound"
                                                            "let adjoin x = x\nlet g : Document =\n  r = 1\n")
    ]


-- A name of a function of no parameters, written as a value, is its result: Ouro has no
-- effects, so the function cannot be told from its value. At the head of a call it is the
-- function, so (c) still calls it.
constants :: Group
constants = Group "Functions: a function of no parameters, named, is its value"
    [ ("a constant is its value",                 compilesToJSON "let c = 1\nlet g : Document =\n  r = c\n"
                                                                 "{\"r\": 1}")
    , ("and (c) still calls it",                  compilesToJSON "let c = 1\nlet g : Document =\n  a = c\n  b = c\n"
                                                                 "{\"a\": 1, \"b\": 1}")
    , ("in an array",                             compilesToJSON "let c = 1\nlet g : Document =\n  r = [ c | 2 ]\n"
                                                                 "{\"r\": [1, 2]}")
    , ("as an argument",                          compilesToJSON "let c =\n  a = 1\nlet f (r : Record) : Record =\n  include r\n  b = 2\nlet g : Document =\n  r = f c\n"
                                                                 "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("added by adjoin",                         compilesToJSON "import std/record\nlet c = 1\nlet g : Document =\n  record/adjoin (k = 0) (k = c)\n"
                                                                 "{\"k\": [0, 1]}")
    , ("under a property",                        compilesToJSON "let c = 1\nlet g : Document =\n  r = c :: Number\n"
                                                                 "{\"r\": 1}")
    , ("a let-bound fn of no parameters",         Lisp.compilesToJSON "(document g (let ($c (fn () 2)) (:a c :b (c))))"
                                                                 "{\"a\": 2, \"b\": 2}")
    , ("one inside a function is evaluated for each call", Lisp.compilesToJSON "(define/procedure mint (x) (let ($k (fn () x)) k)) (document g (:a (mint 1) :b (mint 2)))"
                                                                 "{\"a\": 1, \"b\": 2}")
    , ("a constant named again is the same value", compilesToJSON "let c =\n  n = 1\nlet f x =\n  in    = x\n  again = c\nlet g : Document =\n  a = c\n  b = f c\n  d = c\n"
                                                                 "{\"a\": {\"n\": 1}, \"b\": {\"in\": {\"n\": 1}, \"again\": {\"n\": 1}}, \"d\": {\"n\": 1}}")
    , ("define/constant writes one",              compilesToJSON "let c =\n  n = 1\nlet g : Document =\n  a = c\n  b = c\n"
                                                                 "{\"a\": {\"n\": 1}, \"b\": {\"n\": 1}}")
    , ("with a return type and a doc",            compilesToJSON "let c : Text =\n  doc \"A name.\"\n  \"a\"\nlet g : Document =\n  r = c\n"
                                                                 "{\"r\": \"a\"}")
    , ("whose return type is checked",            failsWith "expectedRefinement = \"Text\""
                                                            "let c : Text = 1\nlet g : Document =\n  r = c\n")
    , ("a define/procedure of no parameters warns", Lisp.warnsWith "The procedure 'c' takes no parameters, so it is a constant"
                                                            "(define/procedure c () 1) (document g (:r c))")
    , ("suggesting define/constant",              Lisp.warnsWith "Perhaps define it as one: let c = value."
                                                            "(define/procedure c () 1) (document g (:r c))")
    , ("as it does with a return type",           Lisp.warnsWith "The procedure 'c' takes no parameters"
                                                            "(define/procedure c #string () \"a\") (document g (:r c))")
    , ("a define/procedure of parameters does not", compilesWithoutWarnings "let f x = x\nlet g : Document =\n  r = f 1\n")
    , ("nor does a fn of none",                   Lisp.compilesWithoutWarnings "(document g (:r (let ($h (fn () 1)) (h))))")
    , ("a name that begins with defn/const is a name", Lisp.failsWith "'defn/constant' cannot begin a form at the top level"
                                                            "(defn/constant c 1) (document g (:r 1))")

      -- define/procedure, define/refinement and define/constant replace defn, defn/property and
      -- defn/const; each old form is an error that names its new one
    , ("defn is now define/procedure",            Lisp.failsWith "defn is now define/procedure: (define/procedure name (args) body)"
                                                            "(defn f (x) x) (document g (:r 1))")
    , ("defn/const is now define/constant",       Lisp.failsWith "defn/const is now define/constant: (define/constant name value)"
                                                            "(defn/const c 1) (document g (:r 1))")
    , ("defn/property is now define/refinement",  Lisp.failsWith "defn/property is now define/refinement: (define/refinement name (<x "
                                                            "(defn/property p (#record r) true) (document g (:r 1))")
    , ("at the old word",                         Lisp.failsWith "line 1, col 2"
                                                            "(defn f (x) x) (document g (:r 1))")
    , ("define on its own is not a definition",   Lisp.failsWith "'define' is not a definition: say what is defined, with define/procedure, define/refinement or define/constant"
                                                            "(define f (x) x) (document g (:r 1))")
    , ("nor is define of another kind",           Lisp.failsWith "'define/graph' is not a definition"
                                                            "(define/graph g (:r 1))")
    , ("define/property is of another kind",      Lisp.failsWith "'define/property' is not a definition: say what is defined, with define/procedure, define/refinement or define/constant"
                                                            "(define/property p (#record r) true) (document g (:r 1))")
    , ("a name that begins with define is a name", compilesToJSON "let defined_thing = 3\nlet g : Document =\n  r = defined_thing\n"
                                                                 "{\"r\": 3}")
    , ("one constant from another",               compilesToJSON "let a = 1\nlet b = a + 1\nlet g : Document =\n  r = b\n"
                                                                 "{\"r\": 2}")
    , ("an imported constant",                    compilesToJSON "import linked_art/vocab\nlet g : Document =\n  r = vocab/artwork\n"
                                                                 "{\"r\": {\"id\": \"http://vocab.getty.edu/aat/300133025\", \"type\": \"Type\", \"_label\": \"Artwork\"}}")
    , ("a fn of no parameters not named stays a function", Lisp.failsWith "a procedure"
                                                                     "(document g (:r (case 1 (otherwise (fn () 3)))))")

      -- It is called as (c) is
    , ("its return type is checked",              failsWith "expectedRefinement = \"Text\""
                                                            "let c : Text = 1\nlet g : Document =\n  r = c\n")
    , ("an error in its body is reported there",  importsFailAt "TYP0000" ("inline-test", 1, 11) ["a Number + a String"] []
                                                                 "let c = 1 + \"a\"\nlet g : Document =\n  r = c\n")
    , ("a constant naming itself is recursion",   failsWith "might never finish"
                                                            "let a = a\nlet g : Document =\n  r = a\n")
    , ("as are two naming each other",            failsWith "might never finish"
                                                            "let a = b\nlet b = a\nlet g : Document =\n  r = a\n")

      -- What it costs: a function of no parameters cannot be passed as a function
    , ("arguments to a constant are an error",    failsWith "It is called (c)."
                                                            "let c = 1\nlet g : Document =\n  r = c 1\n")
    , ("-> calls a constant with the value",      failsWith "It is called (c)."
                                                            "let c = 1\nlet g : Document =\n  r = 5 |> c\n")
    , ("map receives its value",                  failsWith "a function to map with"
                                                            "let c = 1\nlet g : Document =\n  r = map [ 1 | 2 ] c\n")
    , ("a constant is not #function",             Lisp.compilesToJSON "(define/procedure c () 1) (document g (:a (satisfies c #function) :b (satisfies c #number)))"
                                                                 "{\"a\": false, \"b\": true}")
    , ("passed on, it is its value",              Lisp.failsWith "is a Record, not a function"
                                                            "(define/procedure mk () (:v 1)) (define/procedure call (make) (make)) (document g (:r (call mk)))")
    ]


-- A function is documented with one (doc "...") among the direct elements of its body,
-- before or after its result. It is kept with the function and never evaluated, and a
-- doc anywhere else is reported when the file is parsed.
documentation :: Group
documentation = Group "Functions: a body can hold one (doc ...)"
    [ ("a doc before the result",                 compilesLike "let one =\n  doc \"One.\"\n  1\nlet g : Document =\n  r = one\n"
                                                               "let g : Document =\n  r = 1\n")
    , ("a doc after the result",                  compilesLike "let one =\n  doc \"One.\"\n  1\nlet g : Document =\n  r = one\n"
                                                               "let g : Document =\n  r = 1\n")
    , ("a doc with a signature",                  compilesLike "let inc (n : Number) : Number =\n  doc \"Adds one.\"\n  n + 1\nlet g : Document =\n  r = inc 1\n"
                                                               "let g : Document =\n  r = 2\n")
    , ("the doc is kept with the function",       documents "(define/procedure one! () (doc \"One.\") 1) (document g (:r (one!)))" "one!" (Just "One."))
    , ("so is a doc after the result",            documents "(define/procedure one! () 1 (doc \"One.\")) (document g (:r (one!)))" "one!" (Just "One."))
    , ("a function without one has none",         documents "(define/procedure one! () 1) (document g (:r (one!)))" "one!" Nothing)

    -- One doc, a single string, directly in a definition's body
    , ("two docs are an error",                   Lisp.failsWith "is documented more than once"
                                                            "(define/procedure one! () (doc \"One.\") (doc \"Uno.\") 1) (document g (:r (one!)))")
    , ("a doc that is not a string is an error",  Lisp.failsWith "is not a single string"
                                                            "(define/procedure one! () (doc 1) 1) (document g (:r (one!)))")
    , ("a doc of two strings is an error",        Lisp.failsWith "is not a single string"
                                                            "(define/procedure one! () (doc \"One\" \"Uno\") 1) (document g (:r (one!)))")
    , ("a doc inside the result is an error",     Lisp.failsWith "'doc' belongs directly in the body of a definition"
                                                            "(define/procedure one! () (:r 1 :d (doc \"One.\"))) (document g (:r (one!)))")
    , ("even in a function never called",         Lisp.failsWith "'doc' belongs directly in the body of a definition"
                                                            "(define/procedure one! () (:r 1 :d (doc \"One.\"))) (document g (:r 1))")
    , ("a doc in a fn is an error",               Lisp.failsWith "'doc' belongs directly in the body of a definition"
                                                            "(define/procedure one! () (let ($f (fn () (doc \"F.\") 1)) (f))) (document g (:r (one!)))")
    , ("a doc in a graph is an error",            Lisp.failsWith "'doc' belongs directly in the body of a definition"
                                                            "(document g (:r 1 :d (doc \"A graph.\")))")
    , ("doc cannot be a function name",           Lisp.failsWith "'doc' is read by its syntax before any name is bound"
                                                            "(define/procedure doc (x) x) (document g (:r 1))")
    ]
    where
    documents src name expected = withTests 1 . property $
        either (const Nothing) docOf (tokenize "t.ouro" src >>= parseModule) === Just expected
        where
        docOf m = case Map.lookup name (M._functionRegistry m) of
                      Just (M.SomeFunction (M.Function _ _ _ doc _ _ _)) -> Just doc
                      Nothing                                            -> Nothing


-- (define/refinement name (#contract x) body) is a property: a function of the property kind,
-- about one value given with a contract, never a function, whose result is #boolean
properties :: Group
properties = Group "Properties: define/refinement"
    [ ("a property is defined and asked",         Lisp.compilesToJSON "(define/refinement titled (#record r) (has r _label)) (document g (:a <(:_label \"A\") ∈ titled> :b <(:x 1) ∈ titled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("it is a function of the property kind",   withTests 1 . property $
                                                      fmap kindOf (tokenize "t.ouro" "(define/refinement titled (#record r) (has r _label)) (define/procedure f (x) x)" >>= parseModule)
                                                      === Right (Just "property", Just "procedure"))

      -- Its result is #boolean, never written
    , ("its body must be Boolean",                failsWith "expectedRefinement = \"Boolean\", actualRefinement = \"Number\""
                                                            "refinement P =\n  <n ∈ Number : n>\nlet g : Document =\n  r = 1 ∈ P\n")
    , ("it is reported at the body",              failsWith "line 2, col 17"
                                                            "refinement P =\n  <n ∈ Number : n>\nlet g : Document =\n  r = 1 ∈ P\n")
    , ("it has no return type",                   Lisp.failsWith "A refinement always answers true or false, so it has no return type."
                                                            "(define/refinement p #boolean (#number n) true) (document g (:r 1))")
    , ("which is reported at the type",           Lisp.failsWith "line 1, col 22"
                                                            "(define/refinement p #boolean (#number n) true) (document g (:r 1))")

      -- One parameter, with a contract that is not function
    , ("a parameter has a type",                  Lisp.failsWith "The parameter 'n' of the refinement 'P' has no type."
                                                            "(define/refinement p (n) true) (document g (:r 1))")
    , ("a pattern parameter too",                 Lisp.failsWith "The pattern parameter of the refinement 'P' has no type."
                                                            "(define/refinement p ((?a ?b)) true) (document g (:r 1))")
    , ("which can be written before it",          Lisp.compilesToJSON "(define/refinement same (#array (?a ?b)) (eq a b)) (document g (:a <(1 1) ∈ same> :b <(1 2) ∈ same>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("the contract is never #function",         Lisp.failsWith "A refinement's subject cannot be function, which names procedures and refinements together."
                                                            "(define/refinement p (#function f) true) (document g (:r 1))")
    , ("which is reported at the contract",       Lisp.failsWith "line 1, col 23"
                                                            "(define/refinement p (#function f) true) (document g (:r 1))")
    , ("a subject is written apart from its arguments", Lisp.failsWith "A refinement's subject is written apart from its arguments."
                                                            "(define/refinement p (#number a #number b) true) (document g (:r 1))")
    , ("and is never missing",                    Lisp.failsWith "A refinement's subject is written apart from its arguments."
                                                            "(define/refinement p () true) (document g (:r 1))")

      -- Otherwise it is a function as any other
    , ("it can ask itself, going down",           Lisp.compilesToJSON "(define/refinement labelled (#record r) (and (has r _label) (forall (get-or r () part) (fn (p) <p ∈ labelled>)))) (document g (:a <(:_label \"A\" :part ((:_label \"B\"))) ∈ labelled> :b <(:_label \"A\" :part ((:x 1))) ∈ labelled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("it shares the defn's namespace",          failsWith "defined more than once"
                                                            "let titled x = 1\nrefinement Titled =\n  <r ∈ Record : true>\nlet g : Document =\n  r = 1\n")
    , ("it keeps a doc",                          documented "(define/refinement titled (#record r) (doc \"Has a label.\") (has r _label))" "titled" (Just "Has a label."))
    , ("a warning names it a refinement",         Lisp.warnsWith "The refinement 'Titled' is not named in kebab-case"
                                                            "(define/refinement Titled (#record r) true) (document g (:r <(:a 1) ∈ Titled>))")
    , ("as when it replaces a built-in",          warnsWith "The refinement 'Len' replaces ouro/prelude's 'Len'"
                                                            "refinement Len =\n  <xs ∈ Array : true>\nlet g : Document =\n  r = 1\n")
    , ("one without a doc is a warning",          Lisp.warnsWith "The refinement 'Titled' has no doc"
                                                            "(define/refinement titled (#record r) (has r _label)) (document g (:r 1))")
    , ("one with a doc is not",                   compilesWithoutWarnings "refinement Titled =\n  doc \"Has a label.\"\n  Has _label\nlet g : Document =\n  r = 1\n")

      -- Written with a binder, a refinement keeps every rule
    , ("a binder gives it its contract",          Lisp.compilesToJSON "(define/refinement titled (<r ⊢ record>) (has r _label)) (document g (:a <(:_label \"A\") ∈ titled> :b <(:x 1) ∈ titled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("a pattern binder too",                    Lisp.compilesToJSON "(define/refinement same (<(?a ?b) ⊢ array>) (eq a b)) (document g (:a <(1 1) ∈ same> :b <(1 2) ∈ same>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("⊢ gives it no return type",               Lisp.failsWith "A refinement always answers true or false, so it has no return type."
                                                            "(define/refinement p ⊢ boolean (<n ⊢ number>) true) (document g (:r 1))")
    , ("and a binder of function is refused",     Lisp.failsWith "A refinement's subject cannot be function, which names procedures and refinements together."
                                                            "(define/refinement p (<f ⊢ function>) true) (document g (:r 1))")

      -- Its arguments, written in a list after its subject, are given where it is asked
    , ("a refinement takes arguments",            compilesToJSON "refinement Above (n : Number) =\n  doc \"d\"\n  <x ∈ Number : x > n>\nlet g : Document =\n  a = 3 ∈ Above 1\n  b = 1 ∈ Above 3\n"
                                                                 "{\"a\": true, \"b\": false}")
    , ("a refinement of none writes no list",     Lisp.failsWith "A refinement of no arguments writes none: the subject alone"
                                                            "(define/refinement p <n ⊢ number> () true) (document g (:r 1))")
    , ("an argument is never a procedure",        Lisp.failsWith "An argument of the refinement 'P' is data or a refinement, never procedure."
                                                            "(define/refinement p <n ⊢ number> (<f ⊢ procedure>) true) (document g (:r 1))")
    , ("which is reported at its type",           Lisp.failsWith "line 1, col 41"
                                                            "(define/refinement p <n ⊢ number> (<f ⊢ procedure>) true) (document g (:r 1))")
    , ("nor a function",                          Lisp.failsWith "An argument of the refinement 'P' is data or a refinement, never function."
                                                            "(define/refinement p <n ⊢ number> (<f ⊢ function>) true) (document g (:r 1))")
    , ("nor a pattern",                           Lisp.failsWith "An argument of the refinement 'P' is named, never a pattern."
                                                            "(define/refinement p <n ⊢ number> (<(?a ?b) ⊢ array>) true) (document g (:r 1))")
    , ("arguments without types are explained",   Lisp.failsWith "If (kind source) are its arguments, each needs a type"
                                                            "(define/refinement p <r ⊢ record> (kind source) (doc \"d\") true) (document g (:r 1))")

      -- In its subject's type and its body, an argument given a refinement is a type, and one
      -- given data a value, written as a relation's argument
    , ("a vector is defined",                     compilesToJSON "refinement Vector (p : Refinement) (n : Number) =\n  doc \"A sequence of n elements, each in p.\"\n  Array P ∩ Size N\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("a refinement argument is asked in the body", compilesToJSON "refinement In-It (p : Refinement) =\n  doc \"d\"\n  <x ∈ Number : x ∈ P>\nlet g : Document =\n  r = 1\n"
                                                                    "{\"r\": 1}")
    , ("a value argument is a relation's",        compilesToJSON "refinement After (n : Number) =\n  doc \"d\"\n  Gt N\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("and a type as its singleton",             compilesToJSON "refinement P (n : Number) =\n  doc \"d\"\n  Array N\nlet g : Document =\n  a = [ 3 | 3 ] ∈ P 3\n  b = [ 3 | 4 ] ∈ P 3\n"
                                                                 "{\"a\": true, \"b\": false}")
    , ("and a refinement argument never a value", failsWith "A relation's argument in a type is a value written: (gt 1600)."
                                                            "refinement P (q : Refinement) =\n  doc \"d\"\n  Gt Q\nlet g : Document =\n  r = 1\n")
    , ("a misspelt argument has the nearest",     failsWith "Perhaps you meant 'year'."
                                                            "refinement P (year : Number) =\n  doc \"d\"\n  Gt Yeer\nlet g : Document =\n  r = 1\n")
    , ("a procedure's refinement parameter is a type", compilesToJSON "let f (p : Refinement) = 1 :: P\nlet g : Document =\n  r = 1\n"
                                                                      "{\"r\": 1}")
    , ("and any other of its parameters a singleton", compilesToJSON "let f (n : Number) = 1 :: N\nlet g : Document =\n  r = f 1\n"
                                                                     "{\"r\": 1}")
    , ("which another value is not in",           failsWith "RefinementFailed"
                                                            "let f (n : Number) = 1 :: N\nlet g : Document =\n  r = f 2\n")

      -- Applied in a type, a refinement is given as many arguments as it takes, each by its slot:
      -- a refinement slot any type, a literal its singleton; a data slot a value
    , ("a refinement is applied in a type",       compilesToJSON (vector <> "let f (rgb : Vector Number 3) = rgb\nlet g : Document =\n  r = 1\n")
                                                                 "{\"r\": 1}")
    , ("a literal fills a refinement slot",       compilesToJSON (vector <> "let f (rgb : Vector (\"red\" ∪ \"blue\") 2) = rgb\nlet g : Document =\n  r = 1\n")
                                                                 "{\"r\": 1}")
    , ("it is given all its arguments",           failsWith "IncorrectArity {nameOfFunc = \"vector\", expectNoArgs = 3, actualNoArgs = 2}"
                                                            (vector <> "let f (rgb : Vector Number) = rgb\nlet g : Document =\n  r = 1\n"))
    , ("a data slot takes a value",               failsWith "The argument 'n' of the refinement 'Vector' is a value written"
                                                            (vector <> "let f (rgb : Vector Number Text) = rgb\nlet g : Document =\n  r = 1\n"))
    , ("a refinement slot's names are resolved",  failsWith "Unknown refinement: Colour"
                                                            (vector <> "let f (rgb : Vector Colour 3) = rgb\nlet g : Document =\n  r = 1\n"))
    , ("arguments are passed through",            compilesToJSON (vector <> "refinement Same (q : Refinement) (m : Number) =\n  doc \"d\"\n  Vector Q M\nlet g : Document =\n  r = 1\n")
                                                                 "{\"r\": 1}")
    , ("a data argument to a refinement slot is its singleton", compilesToJSON (vector <> "refinement Same (m : Number) =\n  doc \"d\"\n  Vector M 3\nlet g : Document =\n  a = [ 2 | 2 | 2 ] ∈ Same 2\n  b = [ 2 | 2 | 3 ] ∈ Same 2\n")
                                                                              "{\"a\": true, \"b\": false}")
    , ("applied to itself, it must go down",      failsWith "a terminating function call"
                                                            "refinement Loops (p : Refinement) =\n  doc \"d\"\n  Loops P\nlet g : Document =\n  r = 1\n")
    , ("as into its elements",                    compilesToJSON "refinement Nested (p : Refinement) =\n  doc \"d\"\n  Array (Nested P)\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("a binder is named apart from the arguments", Lisp.failsWith "The parameter 'p' is bound more than once."
                                                               "(define/refinement r <xs ⊢ <0 ↦ ?p>> (<p ⊢ refinement>) (doc \"d\")) (document g (:r 1))")

      -- Checked, a refinement applied is its subject's type with its arguments put in place, and
      -- its body run with them bound; each argument in its parameter's type first
    , ("an applied refinement is checked",        compilesToJSON (vector <> "let g : Document =\n  a = [ 1 | 2 | 3 ] ∈ Vector Number 3\n  b = [ 1 | 2 ] ∈ Vector Number 3\n  c = [ \"a\" | \"b\" | \"c\" ] ∈ Vector Number 3\n")
                                                                 "{\"a\": true, \"b\": false, \"c\": false}")
    , ("outside it, its doc is the rule",         failsWith "A sequence of n elements, each in p."
                                                            (vector <> "let f (rgb : Vector Number 3) = rgb\nlet g : Document =\n  r = f [ 1 | 2 ]\n"))
    , ("named as applied",                        failsWith "expectedRefinement = \"Vector Number 3\""
                                                            (vector <> "let f (rgb : Vector Number 3) = rgb\nlet g : Document =\n  r = f [ 1 | 2 ]\n"))
    , ("an argument outside its slot is an error", failsWith "stepPart = Given \"vector\" 3"
                                                             (vector <> "let two : Text = \"two\"\nlet g : Document =\n  a = [ 1 | 2 ] ∈ Vector Number Two\n"))
    , ("refused before, where a value is written", failsWith "The argument 'n' of the refinement 'Vector' is given \\\"three\\\", which is never in its type, Number."
                                                             (vector <> "let f (x : Vector Number \"three\") = x\nlet g : Document =\n  r = 1\n"))
    , ("through a refinement its slot names",     failsWith "is given 9, which is never in its type, Short."
                                                            "refinement Short =\n  doc \"d\"\n  Lt 5\nrefinement R (n : Short) =\n  doc \"d\"\n  Array\nlet f (x : R 9) = x\nlet g : Document =\n  r = 1\n")
    , ("the lattice reads it, its arguments in place", warnsWith "The type Vector Number 3 ∩ Text holds no value"
                                                                 (vector <> "let f (x : Vector Number 3 ∩ Text) = x\nlet g : Document =\n  r = 1\n"))
    , ("a constant is a value given",             compilesToJSON (vector <> "let width : Number = 2\nlet g : Document =\n  a = [ 1 | 2 ] ∈ Vector Number Width\n  b = 3 ∈ Gt Width\n  c = 1 ∈ Gt Width\n")
                                                                 "{\"a\": true, \"b\": true, \"c\": false}")
    , ("arguments passed through are checked",    compilesToJSON (vector <> "refinement Same (q : Refinement) (m : Number) =\n  doc \"d\"\n  Vector Q M\nlet g : Document =\n  a = [ \"x\" | \"y\" ] ∈ Same Text 2\n  b = [ 1 | 2 ] ∈ Same Text 2\n")
                                                                 "{\"a\": true, \"b\": false}")
    , ("a refinement argument is asked in its body", compilesToJSON (inIt <> "let g : Document =\n  a = 3 ∈ In-It Number\n  b = \"x\" ∈ In-It Number\n  c = \"red\" ∈ In-It (\"red\" ∪ \"blue\")\n")
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("as a refinement of the module given",     compilesToJSON (small <> inIt <> "let g : Document =\n  a = 2 ∈ In-It Small\n  b = 5 ∈ In-It Small\n")
                                                                 "{\"a\": true, \"b\": false}")
    , ("by an argument of its name",              compilesToJSON (small <> "refinement In-It (small : Refinement) =\n  doc \"d\"\n  <x ∈ Number : x ∈ Small>\nlet g : Document =\n  a = 2 ∈ In-It Small\n  b = 5 ∈ In-It Small\n")
                                                                 "{\"a\": true, \"b\": false}")
    , ("and never called with it as a value",     failsWith "'In-It' is a refinement, a set of values, and never called."
                                                            (small <> inIt <> "let g : Document =\n  a = in_it 2 small\n"))
    , ("the error asking it instead, its argument a type", failsWith "Perhaps ask it: 2 \\8712 In-It Small."
                                                            (small <> inIt <> "let g : Document =\n  a = in_it 2 small\n"))

      -- Russell's refinement: a subject typed refinement is a type in its body, asked of itself,
      -- never in its signature; a refinement asked of itself goes down into nothing, and is refused
    , ("a refinement subject is asked of itself", Lisp.compilesWithoutWarnings (russellLisp <> "(document g (:r 1))"))
    , ("so is half a body, the other half a type", Lisp.compilesWithoutWarnings (smallLisp <> "(define/refinement mixed <r ⊢ refinement> (doc \"d\") (and <r ∈ small> (not <r ∈ r>))) (document g (:r 1))"))
    , ("a data subject is its singleton, so in itself", compilesToJSON "refinement R =\n  doc \"d\"\n  <x ∈ Number : x ∈ X>\nlet g : Document =\n  r = 5 ∈ R\n"
                                                                       "{\"r\": true}")
    , ("a refinement given another asks it",      compilesToJSON (small <> "refinement Asks (p : Refinement) =\n  doc \"d\"\n  <r ∈ Refinement : r ∈ P>\nlet g : Document =\n  a = small ∈ Asks Refinement\n  b = small ∈ Asks Small\n")
                                                                 "{\"a\": true, \"b\": false}")
    , ("Russell's refinement holds another",      Lisp.compilesToJSON (smallLisp <> russellLisp <> "(document g (:a <small ∈ russell>))")
                                                                 "{\"a\": true}")
    , ("and is refused asked of itself",          Lisp.failsWith "a refinement asked of itself"
                                                            (russellLisp <> "(document g (:a <russell ∈ russell>))"))
    , ("called on itself, refused as any call",   Lisp.failsWith "'Russell' is a refinement, a set of values, and never called."
                                                            (russellLisp <> "(document g (:a (russell russell)))"))
    , ("as is one affirming it, though no paradox", failsWith "a refinement asked of itself"
                                                              "refinement Self =\n  doc \"d\"\n  <r ∈ Refinement : r ∈ R>\nlet g : Document =\n  a = self ∈ Self\n")
    , ("which, asked of another, is run",         compilesToJSON (small <> "refinement Self =\n  doc \"d\"\n  <r ∈ Refinement : r ∈ R>\nlet g : Document =\n  a = small ∈ Self\n")
                                                                 "{\"a\": false}")
    , ("a subject's type never names it",         Lisp.failsWith "The subject 'r' of the refinement 'R' is named in its own signature."
                                                            "(define/refinement r <r ⊢ (∖ refinement r)> (doc \"d\")) (document g (:r 1))")
    , ("nor a data subject's",                    Lisp.failsWith "The subject 'x' of the refinement 'R' is named in its own signature."
                                                            "(define/refinement r <x ⊢ (∩ number x)> (doc \"d\")) (document g (:r 1))")
    , ("however deep",                            Lisp.failsWith "is named in its own signature."
                                                            "(define/refinement r <r ⊢ (record <k ↦ (array r)>)> (doc \"d\")) (document g (:r 1))")
    , ("nor an argument's type",                  Lisp.failsWith "is named in its own signature."
                                                            "(define/refinement r <r ⊢ refinement> (<x ⊢ r>) (doc \"d\")) (document g (:r 1))")
    , ("a body still a type still warns",         warnsWith "The body of the refinement 'R' is a type"
                                                            (small <> "refinement R =\n  doc \"d\"\n  <x ∈ Number : x ∈ Small>\nlet g : Document =\n  r = 1\n"))

      -- Dependent signatures: a parameter's type names the parameters before it, as values, or as
      -- types those declared refinements; the result's type names any; nothing names one after it
    , ("a type names a parameter before it",      compilesToJSON "let later (n : Number) (m : Gt N) : Number =\n  doc \"d\"\n  m\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("the result's type any parameter",         compilesToJSON "let above (n : Number) : Gt N =\n  doc \"d\"\n  n + 1\nlet g : Document =\n  a = above 3\n"
                                                                 "{\"a\": 4}")
    , ("never one after it",                      failsWith "The type of the parameter 'm' names 'n', a parameter after it."
                                                            "let early (m : Gt N) (n : Number) =\n  doc \"d\"\n  m\nlet g : Document =\n  r = 1\n")
    , ("nor its own",                             failsWith "The type of the parameter 'n' names it."
                                                            "let own (n : Gt N) =\n  doc \"d\"\n  n\nlet g : Document =\n  r = 1\n")
    , ("a refinement's arguments in order too",   compilesToJSON "refinement R (n : Number) (m : Gt N) =\n  doc \"d\"\n  Data\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("and never one after it",                  failsWith "The type of the parameter 'm' names 'n', a parameter after it."
                                                            "refinement R (m : Gt N) (n : Number) =\n  doc \"d\"\n  Data\nlet g : Document =\n  r = 1\n")
    , ("a value bound where a type is written",   compilesToJSON "let f (n : Number) : Number =\n  doc \"d\"\n  n :: Gt Limit\n  where limit = 3\nlet g : Document =\n  a = f 5\n"
                                                                 "{\"a\": 5}")
    , ("but a fn bound so is no value",           failsWith "A relation's argument in a type is a value written"
                                                            "let f (n : Number) : Number =\n  doc \"d\"\n  n :: Gt Limit\n  where limit = fn x => x\nlet g : Document =\n  a = f 5\n")

      -- Called, an argument's type sees the arguments before it, and the caller's value sees
      -- none of them: each is checked where the call is written, its type where it is declared
    , ("an argument's type sees the one before it", compilesToJSON (later <> "let g : Document =\n  a = later 1 5\n")
                                                                   "{\"a\": 5}")
    , ("and is refused by it, its value shown",   failsWith "expectedRefinement = \"Gt 9\""
                                                            (later <> "let g : Document =\n  a = later 9 5\n"))
    , ("never by a caller's name for it",         compilesToJSON (later <> "let g : Document =\n  a = later 1 5\n  where n = 100\n")
                                                                 "{\"a\": 5}")
    , ("nor taken by one",                        failsWith "expectedRefinement = \"Gt 9\""
                                                            (later <> "let g : Document =\n  a = later 9 5\n  where n = 0\n"))
    , ("a caller's own assertion reads its own names", failsWith "expectedRefinement = \"Gt 10\""
                                                            (later <> "let g : Document =\n  a = later 1 (5 :: Gt N)\n  where n = 10\n"))
    , ("a refinement given as an argument types the next", compilesToJSON (small <> each <> "let g : Document =\n  a = each small [ 1 | 2 ]\n")
                                                                          "{\"a\": [1, 2]}")
    , ("and refuses what is not in it",           failsWith "expectedRefinement = \"Array P\""
                                                            (small <> each <> "let g : Document =\n  a = each small [ 1 | 7 ]\n"))
    , ("a refinement's arguments in order, called", compilesToJSON (ordered <> "let g : Document =\n  a = 1 ∈ R 1 K\n  where k = 5\n")
                                                                   "{\"a\": true}")
    , ("and refused in order",                    failsWith "expectedRefinement = \"Gt 9\""
                                                            (ordered <> "let g : Document =\n  a = 1 ∈ R 9 K\n  where k = 5\n"))

      -- A value named in a type is its singleton, a parameter's, a binding's or a constant's; and
      -- a later parameter's type sees the parts an earlier one's type binds
    , ("a parameter named as a type is its singleton", compilesToJSON (same <> "let g : Document =\n  a = same 3 3\n")
                                                                      "{\"a\": 3}")
    , ("refusing any other value",                failsWith "RefinementFailed"
                                                            (same <> "let g : Document =\n  a = same 3 4\n"))
    , ("a constant's too",                        compilesToJSON "let three =\n  doc \"d\"\n  3\nlet f (n : Three) : Number =\n  doc \"d\"\n  n\nlet g : Document =\n  a = f 3\n"
                                                                 "{\"a\": 3}")
    , ("a binding shadows a refinement, as its singleton", compilesToJSON (small <> "let g : Document =\n  r = 5 :: Small\n      where small = 5\n")
                                                                          "{\"r\": 5}")
    , ("but a record is no singleton",            failsWith "is a record, which is no singleton type"
                                                            "let f (r : Record) (m : R) : Number =\n  doc \"d\"\n  1\nlet g : Document =\n  a = f (a = 1) 1\n")
    , ("a later type sees an earlier one's binder", compilesToJSON (labelled <> "let g : Document =\n  a = f (_label = 2) [ 1 | 2 ]\n")
                                                                   "{\"a\": 1}")
    , ("and is refused by it",                    failsWith "expectedRefinement = \"Size 3\""
                                                            (labelled <> "let g : Document =\n  a = f (_label = 3) [ 1 | 2 ]\n"))
    , ("an earlier argument refused is refused",  failsWith "actualRefinement = \"a record without _label\""
                                                            (labelled <> "let g : Document =\n  a = f (x = 2) [ 1 | 2 ]\n"))
    , ("as the one error, never one in the type after it", failsWithout "size l"
                                                                         (labelled <> "let g : Document =\n  a = f (x = 2) [ 1 | 2 ]\n"))
    , ("never a binder after it",                 failsWith "names 'l', which a parameter after it binds."
                                                            "let f (s : Size L) (r : Record _label -> ?l ..) : Number =\n  doc \"d\"\n  1\nlet g : Document =\n  a = 1\n")
    , ("an earlier argument named as a value, refused, is the one error", failsWithout "is a value written"
                                                                          (later <> "let g : Document =\n  a = later \"x\" 5\n"))

      -- A failure shows the type as it was checked, its values put in place, and the value given
    , ("a result's type with its values",         failsWith "expectedRefinement = \"Gt 3\""
                                                            "let above (n : Number) : Gt N =\n  doc \"d\"\n  n - 1\nlet g : Document =\n  a = above 3\n")
    , ("the value given, as itself",              failsWith "givenValue = Just \"5\""
                                                            (later <> "let g : Document =\n  a = later 9 5\n"))
    , ("and beside what more is known of it",     failsWith "givenValue = Just \"\\\"Spring\\\", a text without a URI scheme\""
                                                            "let g : Document =\n  a = \"Spring\" :: Uri\n")
    , ("a record by its sketch alone",            failsWith "givenValue = Nothing"
                                                            "let g : Document =\n  a = (a = 1) :: Number\n")
    ]
    where
    later   = "let later (n : Number) (m : Gt N) : Number =\n  doc \"d\"\n  m\n"
    each    = "let each (p : Refinement) (xs : Array P) : Array P =\n  doc \"d\"\n  xs\n"
    ordered = "refinement R (n : Number) (m : Gt N) =\n  doc \"d\"\n  Data\n"
    same    = "let same (n : Number) (m : N) : Number =\n  doc \"d\"\n  m\n"
    labelled = "let f (r : Record _label -> ?l ..) (s : Size L) : Number =\n  doc \"d\"\n  1\n"
    vector ="refinement Vector (p : Refinement) (n : Number) =\n  doc \"A sequence of n elements, each in p.\"\n  Array P ∩ Size N\n"
    inIt   = "refinement In-It (p : Refinement) =\n  doc \"d\"\n  <x ∈ Data : x ∈ P>\n"
    small  = "refinement Small =\n  doc \"Below 3.\"\n  Lt 3\n"
    smallLisp = "(define/refinement small <n ⊢ (lt 3)> (doc \"Below 3.\")) "
    russell = "refinement Russell =\n  doc \"The refinements not in themselves.\"\n  <r ∈ Refinement : not (r ∈ R)>\n"
    russellLisp = "(define/refinement russell <r ⊢ refinement> (doc \"The refinements not in themselves.\") (not <r ∈ r>)) "

    kindOf m = ( kind <$> Map.lookup "titled" (M._functionRegistry m)
               , kind <$> Map.lookup "f" (M._functionRegistry m) )
    kind :: M.SomeFunction -> T.Text
    kind = \case
        M.SomeFunction (M.Function M.RefinementKind _ _ _ _ _ _)  -> "property"
        M.SomeFunction (M.Function M.ProcedureKind _ _ _ _ _ _) -> "procedure"
    documented src name expected = withTests 1 . property $
        either (const Nothing) docOf (tokenize "t.ouro" src >>= parseModule) === Just expected
        where
        docOf m = case Map.lookup name (M._functionRegistry m) of
                      Just (M.SomeFunction (M.Function _ _ _ doc _ _ _)) -> Just doc
                      Nothing                                            -> Nothing


-- #titled x asserts a property: the property is called on the value, which passes on when it
-- answers true. The static analysis resolves every tag before anything is evaluated.
assertions :: Group
assertions = Group "Properties: assertions, #titled x"
    [ ("a value with it passes on",               Lisp.compilesToJSON (titledLisp <> "(document g (:r #titled (:_label \"A\")))")
                                                                 "{\"r\": {\"_label\": \"A\"}}")
    , ("a value without it fails",                Lisp.failsWith "expectedRefinement = \"Titled\", actualRefinement = \"a record\""
                                                            (titledLisp <> "(document g (:r #titled (:x 1)))"))
    , ("at the value",                            Lisp.failsWith "line 1, col 82"
                                                            (titledLisp <> "(document g (:r #titled (:x 1)))"))
    , ("with its doc as the rule it broke",       Lisp.failsWith "Titled: Has a label."
                                                            "(define/refinement titled (#record r) (doc \"Has a label.\") (has r _label)) (document g (:r #titled (:x 1)))")
    , ("or saying it has none",                   Lisp.failsWith "Titled has no doc, so the rule it asserts cannot be shown."
                                                            (titledLisp <> "(document g (:r #titled (:x 1)))"))
    , ("an error inside it stays that error",     Lisp.failsWith "expectedRefinement = \"Record\", actualRefinement = \"Text\""
                                                            (titledLisp <> "(document g (:r #titled \"a\"))"))
    , ("outside its domain, at the value",         Lisp.failsWith "line 1, col 82"
                                                            (titledLisp <> "(document g (:r #titled \"a\"))"))

      -- Wherever a built-in property is written
    , ("satisfies asks it",                       Lisp.compilesToJSON (titledLisp <> "(document g (:a (satisfies (:_label \"A\") #titled) :b (satisfies (:x 1) #titled)))")
                                                                 "{\"a\": true, \"b\": false}")
    , ("as a case branch's head",                 Lisp.compilesToJSON (titledLisp <> "(document g (:r (case (:x 1) ((satisfies #titled) \"titled\") (otherwise \"untitled\"))))")
                                                                 "{\"r\": \"untitled\"}")
    , ("satisfies answers false outside its domain", Lisp.compilesToJSON (titledLisp <> "(document g (:r (satisfies \"a\" #titled)))")
                                                                 "{\"r\": false}")
    , ("a parameter's contract",                 Lisp.compilesToJSON (titledLisp <> "(define/procedure name-of (#titled r) (get r _label)) (document g (:r (name-of (:_label \"A\"))))")
                                                                 "{\"r\": \"A\"}")
    , ("which an argument without it fails",      Lisp.failsWith "line 1, col 137"
                                                            (titledLisp <> "(define/procedure name-of (#titled r) (get r _label)) (document g (:r (name-of (:x 1))))"))
    , ("a return type",                           Lisp.failsWith "line 1, col 92"
                                                            (titledLisp <> "(define/procedure mint #titled () (:x 1)) (document g (:r mint))"))

      -- Every tag is resolved as written, before anything is evaluated
    , ("an unknown one is reported at the tag",   Lisp.failsWith "line 1, col 74"
                                                            (titledLisp <> "(document g (:r #titeld (:_label \"A\")))"))
    , ("with the nearest property",               Lisp.failsWith "Perhaps you meant: 'Titled'?"
                                                            (titledLisp <> "(document g (:r #titeld (:_label \"A\")))"))
    , ("or built-in name",                        failsWith "Perhaps you meant: 'Date'?"
                                                            "let g : Document =\n  r = \"a\" :: Str\n")
    , ("every built-in name in the tree",         failsWith "Perhaps you meant: 'Duration'?"
                                                            "let g : Document =\n  r = \"P1D\" :: Duraton\n")
    , ("in a function no graph calls",            Lisp.failsWith "Unknown refinement: Titeld"
                                                            (titledLisp <> "(define/procedure unused (r) #titeld r) (document g (:r 1))"))
    , ("and in a parameter's contract",           failsWith "Unknown refinement: Titeld"
                                                            "let f (r : Titeld) = r\nlet g : Document =\n  r = 1\n")
    , ("a function is not a refinement",          failsWith "'F' is a function, not a refinement, so it cannot be asserted."
                                                            "let f x = x\nlet g : Document =\n  r = 1 :: F\n")

      -- A tag is a call of its property, so recursion through it must go down
    , ("asserting itself on a part goes down",    Lisp.compilesToJSON "(define/refinement labelled (#record r) (and (has r _label) (forall (get-or r () part) (fn (#record p) (satisfies p #labelled))))) (document g (:a <(:_label \"A\" :part ((:_label \"B\"))) ∈ labelled> :b <(:_label \"A\" :part ((:x 1))) ∈ labelled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("on the whole value it is recursion",      Lisp.failsWith "'p' calls itself"
                                                            "(define/refinement p (#record r) (satisfies r #p)) (document g (:r (p (:a 1))))")
    , ("as is being its own contract",            failsWith "'p' calls itself"
                                                            "refinement P =\n  <x ∈ P : true>\nlet g : Document =\n  r = p 1\n")
    ]
    where
    titled = "refinement Titled =\n  <r ∈ Record : r ∈ Has _label>\n"
    titledLisp = "(define/refinement titled (<r ⊢ record>) (has r _label)) "
