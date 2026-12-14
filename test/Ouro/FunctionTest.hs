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
import           Utils                       (compilesLike, compilesToJSON,
                                              compilesWithoutWarnings,
                                              failsToCompile, failsWith,
                                              failsWithout, importsFailAt,
                                              warnsWith)


-- A function body is exactly one expression: its result, written exactly as it would be
-- anywhere else. Private values are bound around it with let.
expressionBodies :: Group
expressionBodies = Group "Functions: a body is one result expression"
    [ ("a literal result",                        compilesLike "(define/procedure getty! () \"http://vocab.getty.edu/aat/\") (document g (:u (getty!)))"
                                                               "(document g (:u \"http://vocab.getty.edu/aat/\"))")
    , ("a call's result",                         compilesLike "(define/procedure add-one! (n) (+ 1 n)) (document g (:r (add-one! 1)))"
                                                               "(document g (:r 2))")
    , ("an array of one",                         compilesLike "(define/procedure one! () (\"lit\")) (document g (:r (one!)))"
                                                               "(document g (:r (\"lit\")))")
    , ("an array",                                compilesLike "(define/procedure ids! () (1 2 3)) (document g (:r (ids!)))"
                                                               "(document g (:r (1 2 3)))")
    , ("a record",                                compilesLike "(define/procedure person! (who) (:type \"Person\" :_label who)) (document g (:r (person! \"Manet\")))"
                                                               "(document g (:r (:type \"Person\" :_label \"Manet\")))")
    , ("a let around a record",                   compilesLike (T.unlines
                                                                 [ "(define/procedure node! (x)"
                                                                 , "  (let ($next (+ x 1))"
                                                                 , "    (:value next)))"
                                                                 , "(document g (:r (node! 1)))" ])
                                                               "(document g (:r (:value 2)))")
    , ("a let around a primitive",               compilesLike "(define/procedure twice-next! (x) (let ($next (+ x 1)) (* next 2))) (document g (:r (twice-next! 1)))"
                                                               "(document g (:r 4))")
    , ("a let-bound fn in the body",             compilesLike "(define/procedure outer! () (let ($inner (fn () 7)) (inner))) (document g (:r (outer!)))"
                                                               "(document g (:r 7))")

    -- The old forms are errors
    , ("a spliced record body is an error",       failsToCompile "(define/procedure person! (who) :type \"Person\" :_label who) (document g (:r (person! \"Manet\")))")
    , ("return is no longer a special form",      failsToCompile "(define/procedure id! (x) (return x)) (document g (:r (id! 1)))")
    , ("two result expressions are an error",     failsToCompile "(define/procedure two! () 1 2) (document g (:r (two!)))")
    , ("a define in a body is an unbound call",   failsToCompile "(define/procedure none! () (define :a 1)) (document g (:r (none!)))")
    ]


-- Function names are plain symbols, sharing one namespace with values: whichever
-- binding is innermost wins. A trailing '!' is still allowed, but no longer required.
plainNames :: Group
plainNames = Group "Functions: names are plain symbols, in one namespace"
    [ ("a function with a plain name",             compilesLike "(define/procedure twice (x) (* 2 x)) (document g (:r (twice 2)))"
                                                                "(document g (:r 4))")
    , ("a constant with a plain name",             compilesLike "(define/procedure getty () \"http://vocab.getty.edu/aat/\") (document g (:u (getty)))"
                                                                "(document g (:u \"http://vocab.getty.edu/aat/\"))")
    , ("a local function with a plain name",       compilesLike "(define/procedure outer () (let ($inner (fn () 7)) (inner))) (document g (:r (outer)))"
                                                                "(document g (:r 7))")
    , ("functions passed as values",               compilesLike "(define/procedure apply-to (f x) (f x)) (define/procedure inc (n) (+ n 1)) (document g (:r (apply-to inc 1)))"
                                                                "(document g (:r 2))")
    , ("a key never shadows a function",           compilesToJSON "(define/procedure label () \"function\") (document g (:label \"value\" :r (label)))"
                                                                "{\"label\": \"value\", \"r\": \"function\"}")

    -- Compiles today, and must keep compiling
    , ("a trailing ! is still allowed",            compilesLike "(define/procedure legacy! () 1) (document g (:r (legacy!)))"
                                                                "(document g (:r 1))")

    -- Checked by message: today every program here already fails, but for another reason
    , ("a let value shadows a top-level function", compilesLike "(define/procedure label () \"function\") (document g (let ($label \"value\") (:r label)))"
                                                                "(document g (:r \"value\"))")
    , ("a function defined twice",                 failsWith "defined more than once"
                                                             "(define/procedure f () 1) (define/procedure f () 2) (document g (:r (f)))")
    , ("a function named after a special form shadows it", compilesToJSON "(define/procedure get (x) x) (document g (:r (get 1)))"
                                                             "{\"r\": 1}")
    , ("calling a value that shadows a function",  failsWith "not a function"
                                                             "(define/procedure label () \"function\") (document g (let ($label \"value\") (:r (label))))")

      -- A define/procedure may take a built-in's name, and replaces it everywhere, with a warning
    , ("a defn named after a built-in warns",      warnsWith "The procedure 'eq' replaces ouro/prelude's 'eq'"
                                                             "(define/procedure eq (a b) true) (document g (:r (eq 1 2)))")
    , ("= is a name like any other, not eq",       compilesToJSON "(define/procedure = (a b) true) (document g (:r (= 1 2) :s (eq 1 2)))"
                                                                  "{\"r\": true, \"s\": false}")
    , ("it replaces calls",                        compilesToJSON "(define/procedure eq (a b) true) (document g (:r (eq 1 2)))"
                                                                  "{\"r\": true}")
      -- A comparison heading a branch asks it, as a relation, which a procedure is not
    , ("and a branch asking it is refused",        failsWith "'Eq' is a function, not a refinement"
                                                              "(define/procedure eq (a b) true) (document g (:s (case 1 ((eq 2) \"guard\") (otherwise \"no\"))))")
    , ("other names do not warn",                  compilesWithoutWarnings "(define/procedure mine (a b) true) (document g (:r (mine 1 2)))")

      -- Functions and graphs are named in kebab-case, with a warning otherwise
    , ("a camelCase defn warns",                   warnsWith "Perhaps rename it 'make-place'"
                                                             "(define/procedure makePlace () 1) (document g (:r (makePlace)))")
    , ("so does a snake_case one",                 warnsWith "Perhaps rename it 'make-place'"
                                                             "(define/procedure make_place () 1) (document g (:r (make_place)))")
    , ("and a document",                              warnsWith "The document 'myGraph' is not named in kebab-case"
                                                             "(document g (:r 1)) (document myGraph (:r 2))")
    , ("keys and local bindings are exempt",       compilesWithoutWarnings "(document g (let ($myValue 1) (:_label \"x\" :myKey myValue)))")
    ]


-- A signature's types are built-in properties in a function's header: one between the
-- name and the parameters for the result, and one before a parameter for that one. A
-- property checks (and converts to #uri or #date) exactly as it would anywhere else. An
-- argument is checked where the call is written, and the result where the body is.
signatures :: Group
signatures = Group "Functions: signatures are properties in the header"
    [ ("a typed defn",                            compilesToJSON "(define/procedure node #record (#uri id type) (:id id :type type)) (document g (:r (node \"https://a.org/x\" \"Type\")))"
                                                                 "{\"r\": {\"id\": \"https://a.org/x\", \"type\": \"Type\"}}")
    , ("a typed fn",                              compilesToJSON "(document g (let ($double (fn #number (#number n) (* n 2))) (:r (double 21))))"
                                                                 "{\"r\": 42}")
    , ("an untyped parameter beside a typed one", compilesToJSON "(define/procedure pair (#number a b) (array a b)) (document g (:r (pair 1 \"two\")))"
                                                                 "{\"r\": [1, \"two\"]}")
    , ("a typed parameter converts to a date",    compilesToJSON "(define/procedure year-end #date (#date d) (+ d (thru (years 1)))) (document g (:r (year-end \"2020-01-01T00:00:00Z\")))"
                                                                 "{\"r\": \"2021-12-31T23:59:59Z\"}")
    , ("#record and #array in a signature",       compilesToJSON "(define/procedure wrap #array (#record r) (array r)) (document g (:r (wrap (:a 1))))"
                                                                 "{\"r\": [{\"a\": 1}]}")
    , ("#function in a signature",                compilesToJSON "(define/procedure apply #number (#function f x) (f x)) (document g (:r (apply (fn (n) (+ n 1)) 1)))"
                                                                 "{\"r\": 2}")
    , ("#record and #array are properties anywhere", compilesToJSON "(document g (:r #record (:a 1) :s #array (1 2)))"
                                                                 "{\"r\": {\"a\": 1}, \"s\": [1, 2]}")

    -- Mismatches, checked by message and by where they are reported
    , ("an argument of the wrong type",           failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "(define/procedure double (#number n) (* n 2)) (document g (:r (double \"x\")))")
    , ("it is reported at the argument",          failsWith "line 1, col 71"
                                                            "(define/procedure double (#number n) (* n 2)) (document g (:r (double \"x\")))")
    , ("an unused argument is still checked",     failsWith "expectedRefinement = \"Number\""
                                                            "(define/procedure second (#number a b) b) (document g (:r (second \"x\" 2)))")
    , ("a result of the wrong type",              failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "(define/procedure label #number (who) (+ who \"!\")) (document g (:r (label \"a\")))")
    , ("it is reported at the body",              failsWith "line 1, col 39"
                                                            "(define/procedure label #number (who) (+ who \"!\")) (document g (:r (label \"a\")))")
    , ("a fn result of the wrong type",           failsWith "expectedRefinement = \"Text\""
                                                            "(document g (let ($f (fn #string (n) n)) (:r (f 1))))")
    , ("a value that is not a function",          failsWith "expectedRefinement = \"Function\""
                                                            "(define/procedure apply (#function f x) (f x)) (document g (:r (apply 1 2)))")
    , ("a type needs a parameter after it",       failsWith "written in a binder"
                                                            "(define/procedure f (#number) 1) (document g (:r (f)))")

    -- A return type says what the result is, so a typed one-value array is not a mistake
    , ("⊢ array silences the one-value warning",  compilesWithoutWarnings "(define/constant f ⊢ array (\"x\")) (document g (:r (f) :s (let ($h (fn ⊢ array () (\"y\"))) (h))))")

      -- A binder, <n ⊢ number>, types a parameter, and ⊢ after the name the result: the same
      -- signatures, the requirement a refinement's name
    , ("a binder types a parameter",              compilesToJSON "(define/procedure node ⊢ record (<id ⊢ uri> type) (:id id :type type)) (document g (:r (node \"https://a.org/x\" \"Type\")))"
                                                                 "{\"r\": {\"id\": \"https://a.org/x\", \"type\": \"Type\"}}")
    , ("and converts as a tag does",              compilesToJSON "(define/procedure year-end ⊢ date (<d ⊢ date>) (+ d (thru (years 1)))) (document g (:r (year-end \"2020-01-01T00:00:00Z\")))"
                                                                 "{\"r\": \"2021-12-31T23:59:59Z\"}")
    , ("a pattern binder",                        compilesToJSON "(define/procedure first-of (<(?a ?b) ⊢ array>) a) (document g (:r (first-of (1 2))))"
                                                                 "{\"r\": 1}")
    , ("a binder in a fn, and its return type",   compilesToJSON "(document g (let ($double (fn ⊢ number (<n ⊢ number>) (* n 2))) (:r (double 21))))"
                                                                 "{\"r\": 42}")
    , ("a constant's return type",                compilesToJSON "(define/constant c ⊢ text \"a\") (document g (:r c))"
                                                                 "{\"r\": \"a\"}")
    , ("old and new together",                    compilesToJSON "(define/procedure pair (#number a <b ⊢ text>) (array a b)) (document g (:r (pair 1 \"two\")))"
                                                                 "{\"r\": [1, \"two\"]}")
    , ("a binder's argument is checked",          failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "(define/procedure double (<n ⊢ number>) (* n 2)) (document g (:r (double \"x\")))")
    , ("at the argument",                         failsWith "line 1, col 74"
                                                            "(define/procedure double (<n ⊢ number>) (* n 2)) (document g (:r (double \"x\")))")
    , ("and ⊢'s result",                          failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "(define/procedure label ⊢ number (who) (+ who \"!\")) (document g (:r (label \"a\")))")
    , ("a fn's ⊢ result",                         failsWith "expectedRefinement = \"Text\""
                                                            "(document g (let ($f (fn ⊢ text (n) n)) (:r (f 1))))")
    , ("a binder asserts, so ∈ is no binder",     failsWith "A parameter's binder is a name or a pattern, then"
                                                            "(define/procedure f (<n ∈ number>) n) (document g (:r (f 1)))")
    , ("nor is a chain",                          failsWith "A parameter's binder is a name or a pattern, then"
                                                            "(define/procedure f (<n ⊢ number ⊢ number>) n) (document g (:r (f 1)))")
    , ("a requirement is a type",                 failsWith "A type is a refinement's name"
                                                            "(define/procedure f (<n ⊢ (array)>) n) (document g (:r (f 1)))")
    , ("as a return type's is",                   failsWith "A type is a refinement's name"
                                                            "(define/procedure f ⊢ (make array) (n) n) (document g (:r (f 1)))")
    , ("a value is a return type, its singleton", failsWith "role = ResultOf (Defined \"f\")"
                                                            "(define/procedure f ⊢ 1 (n) n) (document g (:a (f 1) :b (f 2)))")
    , ("a constant of ⊢ text still warns",      warnsWith "The procedure 'c' takes no parameters"
                                                            "(define/procedure c ⊢ text () \"a\") (document g (:r c))")
    ]


-- A call with '?' holes among its arguments is a function of its holes. Each '?' is a new
-- parameter, a named hole '?n' is one parameter however often it is written, and a hole
-- belongs to the call it is an argument of.
placeholders :: Group
placeholders = Group "Functions: a call with holes is a function of them"
    [ ("a call with a hole is a function",        compilesToJSON "(document g (let ($inc (+ ? 1)) (:r (inc 41))))"
                                                                 "{\"r\": 42}")
    , ("a hole can stand for any argument",       compilesToJSON "(define/procedure node (id type) (:id id :type type)) (document g (let ($typed (node ? \"Type\")) (:r (typed \"x\"))))"
                                                                 "{\"r\": {\"id\": \"x\", \"type\": \"Type\"}}")
    , ("each ? is a parameter, in order",         compilesToJSON "(document g (let ($sub (- ? ?)) (:r (sub 10 3))))"
                                                                 "{\"r\": 7}")
    , ("a named hole is one parameter",           compilesToJSON "(document g (let ($sq (* ?n ?n)) (:r (sq 7))))"
                                                                 "{\"r\": 49}")
    , ("parameters follow first appearance",      compilesToJSON "(document g (let ($f (array ?a ?b ?a)) (:r (f 1 10))))"
                                                                 "{\"r\": [1, 10, 1]}")
    , ("an operator takes a hole for either operand", compilesToJSON "(document g (let ($f (+ ? 1) $g (- 10 ?)) (:r (f 10) :s (g 3))))"
                                                                 "{\"r\": 11, \"s\": 7}")
    , ("special forms take holes",                compilesToJSON "(document g (let ($second (get ? 1) $a (get ? a)) (:r (second (10 20)) :s (a (:a 5)))))"
                                                                 "{\"r\": 20, \"s\": 5}")
    , ("insert, replace-at and array take holes",  compilesToJSON "(document g (let ($ins (insert (1 2) 0 ?) $rep (replace-at (1 2) 0 ?) $pair (array ? ?)) (:r (ins 0) :s (rep 9) :t (pair 1 2))))"
                                                                 "{\"r\": [0, 1, 2], \"s\": [9, 2], \"t\": [1, 2]}")
    , ("a placeholder is a value",                compilesToJSON "(define/procedure apply (f x) (f x)) (document g (:r (apply (+ ? 1) 1)))"
                                                                 "{\"r\": 2}")
    , ("a placeholder closes over its scope",     compilesToJSON "(define/procedure adder (n) (+ ? n)) (document g (let ($add10 (adder 10)) (:r (add10 5))))"
                                                                 "{\"r\": 15}")
    , ("a case body can be a placeholder",        compilesToJSON "(document g (:r (case (1 2) ((?a ?b) (let ($add (+ ? b)) (add a))) (otherwise 0))))"
                                                                 "{\"r\": 3}")

    -- A typed hole is a typed parameter: it converts, and a mismatch is reported at the call
    , ("a typed hole converts",                   compilesToJSON "(document g (let ($y (+ #date ? (years 1))) (:r (y \"2020-01-01T00:00:00Z\"))))"
                                                                 "{\"r\": \"2021-01-01T00:00:00Z\"}")
    , ("a named hole is typed where it is written", compilesToJSON "(document g (let ($f (+ #number ?x ?x)) (:r (f 2))))"
                                                                 "{\"r\": 4}")
    , ("a typed hole is checked at the call",     failsWith "line 1, col 105"
                                                            "(define/procedure node (id type) (:id id :type type)) (document g (let ($n (node #number ? \"T\")) (:r (n \"x\"))))")
    , ("an untyped hole is checked at the hole",  failsWith "line 1, col 76"
                                                            "(define/procedure double (#number n) (* n 2)) (document g (let ($d (double ?)) (:r (d \"x\"))))")

    -- Errors
    , ("a hole belongs to the innermost call",    failsWith "role = ArgumentOf (Primitive \"*\") 2"
                                                            "(define/procedure apply (f x) (f x)) (document g (:r (apply (* 2 (+ ? 1)) 3)))")
    , ("it takes one argument per parameter",     failsWith "IncorrectArity"
                                                            "(document g (let ($inc (+ ? 1)) (:r (inc 1 2))))")
    , ("a hole outside a call is an error",       failsWith "can only be written as an argument of a call"
                                                            "(document g (:r (1 ?)))")
    , ("a hole as a let's value is an error",     failsWith "can only be written as an argument of a call"
                                                            "(document g (let ($b ?) (:r b)))")
    , ("a hole in a record argument is an error", failsWith "can only be written as an argument of a call"
                                                            "(define/procedure f (x) x) (document g (:r (f (:a ?))))")
    , ("a rest hole belongs in a pattern",        failsWith "can only be written in a pattern"
                                                            "(document g (:r (+ ?..xs 1)))")
    ]


-- (map f array) calls f on each element of an Array. Each call is an ordinary call, so
-- arity, signatures and the recursion check apply as they do anywhere else.
mapping :: Group
mapping = Group "Functions: map calls a function on each element"
    [ ("map with a placeholder",                  compilesToJSON "(document g (:r (map (1 2 3) (+ ? 1))))"
                                                                 "{\"r\": [2, 3, 4]}")
    , ("map with a defn",                         compilesToJSON "(define/procedure label (who) (:_label who)) (document g (:r (map (\"Manet\" \"Proust\") label)))"
                                                                 "{\"r\": [{\"_label\": \"Manet\"}, {\"_label\": \"Proust\"}]}")
    , ("map with a fn over records",              compilesToJSON "(document g (:r (map ((:id 1) (:id 2)) (fn (r) (get r id)))))"
                                                                 "{\"r\": [1, 2]}")
    , ("map with a built-in",                     compilesToJSON "(document g (:r (map (map (1 2) years) (+ #date \"2020-01-01T00:00:00Z\" ?))))"
                                                                 "{\"r\": [\"2021-01-01T00:00:00Z\", \"2022-01-01T00:00:00Z\"]}")
    , ("map over an empty array",                 compilesToJSON "(document g (:r (map () (+ ? 1)) :s (map #array-empty (+ ? 1))))"
                                                                 "{\"r\": [], \"s\": []}")
    , ("map with a hole is a function",           compilesToJSON "(document g (let ($inc-all (map ? (+ ? 1))) (:r (inc-all (1 2)))))"
                                                                 "{\"r\": [2, 3]}")
    , ("map is only reserved as a function name", compilesToJSON "(document g (let ($map 5) (:map map :r map)))"
                                                                 "{\"map\": 5, \"r\": 5}")

    -- Each element is checked by the function's signature, and reported at the Array
    , ("a typed parameter checks each element",   failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "(define/procedure double (#number n) (* n 2)) (document g (:r (map (1 \"x\" 3) double)))")
    , ("it is reported at the array",             failsWith "line 1, col 68"
                                                            "(define/procedure double (#number n) (* n 2)) (document g (:r (map (1 \"x\" 3) double)))")
    , ("a result is checked by the return type",  failsWith "expectedRefinement = \"Number\""
                                                            "(document g (:r (map (\"a\") (fn #number (n) (+ n \"!\")))))")

    -- Errors
    , ("the function takes one argument",         failsWith "IncorrectArity"
                                                            "(document g (:r (map (1 2) (fn (a b) a))))")
    , ("map needs a function",                    failsWith "a function to map with"
                                                            "(document g (:r (map (1 2) 1)))")
    , ("map needs an array",                      failsWith "an Array to map over"
                                                            "(document g (:r (map 5 (+ ? 1))))")
    , ("a record is not an array",                failsWith "an Array to map over"
                                                            "(document g (:r (map (:a 1) (+ ? 1))))")
    , ("map takes an array and a function",       failsWith "map is written map xs f"
                                                            "(document g (:r (map (+ ? 1))))")
    , ("map can name a function, which shadows it", compilesToJSON "(define/procedure map (x) x) (document g (:r (map 1)))"
                                                            "{\"r\": 1}")
    , ("a function maps itself until an element is no Array", failsWith "an Array to map over"
                                                            "(define/procedure f (x) (map x f)) (document g (:r (f (1))))")
    ]


-- A parameter can be a pattern, written as a case pattern is. It takes one argument, which
-- is matched when the function is called, and its holes are bound around the body.
destructuring :: Group
destructuring = Group "Functions: a parameter can be a pattern"
    [ ("an array pattern parameter",              compilesToJSON "(document g (let ($swap (fn ((?a ?b)) (array b a))) (:r (swap (1 2)))))"
                                                                 "{\"r\": [2, 1]}")
    , ("a record pattern parameter",              compilesToJSON "(define/procedure label-of ((:_label ?l)) l) (document g (:r (label-of (:type \"Type\" :_label \"Beauty\"))))"
                                                                 "{\"r\": \"Beauty\"}")
    , ("a rest hole in a parameter",              compilesToJSON "(document g (let ($tail (fn ((?h ?..t)) t)) (:r (tail (1 2 3)))))"
                                                                 "{\"r\": [2, 3]}")
      -- A head before the rest hole makes a parameter that takes at least one element, as a
      -- null result needs at least one source; the whole is rebuilt with ∪, as a set
    , ("so a parameter can take at least one element", failsWith "expectedType = \"an array of 1 or more elements\""
                                                            "(define/procedure sources (#string s (?first ?..rest)) s) (document g (:r (sources \"a\" ())))")
    , ("and is rebuilt with ∪",                   compilesToJSON "(define/procedure sources ((?first ?..rest)) (∪ (array first) rest)) (document g (:a (sources (1)) :b (sources (1 2 3)) :c (sources (1 2 1))))"
                                                                 "{\"a\": [1], \"b\": [1, 2, 3], \"c\": [1, 2]}")
    , ("a literal in a pattern is compared",      compilesToJSON "(document g (let ($f (fn ((\"Person\" ?l)) l)) (:r (f (\"Person\" \"Manet\")))))"
                                                                 "{\"r\": \"Manet\"}")
    , ("a pattern beside a named parameter",      compilesToJSON "(define/procedure sum (base (?a ?b)) (+ base (+ a b))) (document g (:r (sum 1 (2 3))))"
                                                                 "{\"r\": 6}")
    , ("a property before a pattern",             compilesToJSON "(document g (let ($f (fn (#array (?a ?b)) (+ a b))) (:r (f (1 2)))))"
                                                                 "{\"r\": 3}")
    , ("map with a pattern parameter",            compilesToJSON "(document g (:r (map ((\"allan\" \"Scott Allan\") (\"beeny\" \"Emily Beeny\")) (fn ((?slug ?label)) (:id slug :_label label)))))"
                                                                 "{\"r\": [{\"id\": \"allan\", \"_label\": \"Scott Allan\"}, {\"id\": \"beeny\", \"_label\": \"Emily Beeny\"}]}")
    , ("a defn's pattern is desugared",           compilesToJSON "(define/procedure f (((let ($n 6) n) ?x)) x) (document g (:r (f (6 1))))"
                                                                 "{\"r\": 1}")
    , ("as a fn's pattern is",                    compilesToJSON "(document g (let ($f (fn (((let ($n 6) n) ?x)) x)) (:r (f (6 1)))))"
                                                                 "{\"r\": 1}")

    -- A pattern's values are evaluated where the function is defined, not among its parameters
    , ("a defn's pattern sees the module",        compilesToJSON "(define/procedure kind () \"Type\") (define/procedure label-of ((:type (kind) :_label ?l)) l) (document g (:r (label-of (:type \"Type\" :_label \"Beauty\"))))"
                                                                 "{\"r\": \"Beauty\"}")
    , ("a fn's pattern sees its scope",           compilesToJSON "(document g (let ($k \"Type\" $f (fn ((:type k :_label ?l)) l)) (:r (f (:type \"Type\" :_label \"Beauty\")))))"
                                                                 "{\"r\": \"Beauty\"}")
    , ("but not the other parameters",            failsWith "variableName = \"kind\""
                                                            "(define/procedure label-if (kind (:type kind :_label ?l)) l) (document g (:r (label-if \"Type\" (:type \"Type\" :_label \"Beauty\"))))")
    , ("a pattern cannot call its own function",  failsWith "a recursive function call"
                                                            "(define/procedure f (((f 1) ?x)) x) (document g (:r (f (1 2))))")

    -- A pattern is one parameter, matched at the call, and a mismatch is reported at the argument
    , ("a pattern takes one argument",            failsWith "IncorrectArity"
                                                            "(document g (let ($f (fn ((?a ?b)) a)) (:r (f 1 2))))")
    , ("an unused pattern is still matched",      failsWith "expectedType = \"an array\""
                                                            "(document g (let ($f (fn ((?a ?b)) 1)) (:r (f 5))))")
    , ("it is reported at the argument",          failsWith "line 1, col 47"
                                                            "(document g (let ($f (fn ((?a ?b)) 1)) (:r (f 5))))")
    , ("in map it is reported at the array",      failsWith "line 1, col 22"
                                                            "(document g (:r (map ((1 2) (3)) (fn ((?a ?b)) a))))")

    -- A mismatch says what the pattern needs and where: a missing key as a path's, with the keys there
    , ("a missing key is named, with the keys there", failsWith "MissingPathKey {missingKey = \"_label\", availableKeys = [\"name\"]}"
                                                            "(define/procedure label-of ((:_label ?l)) l) (document g (:r (label-of (make record :name \"x\"))))")
    , ("and where it is missing",                 failsWith "which needs 'carried_out_by' at produced_by."
                                                            "(define/procedure maker-of ((:produced_by (:carried_out_by ?who))) who) (document g (:r (maker-of (make record :produced_by (make record :took_place_at \"x\")))))")
    , ("a value that is no record",               failsWith "expectedType = \"a record\", actualType = \"a Number\""
                                                            "(define/procedure label-of ((:_label ?l)) l) (document g (:r (label-of 5)))")
    , ("an array of another length",              failsWith "expectedType = \"an array of 2 elements\", actualType = \"an array of 3 elements\""
                                                            "(define/procedure first-of ((?a ?b)) a) (document g (:r (first-of (make array 1 2 3))))")
    , ("a value written in the pattern, and where", failsWith "which needs \\\"Person\\\" at 0."
                                                            "(define/procedure person-label ((\"Person\" ?l)) l) (document g (:r (person-label (make array \"Group\" \"x\"))))")
    , ("the refinement is checked before the pattern", failsWith "expectedRefinement = \"Record\""
                                                            "(document g (let ($f (fn (#record (?a ?b)) a)) (:r (f (1 2)))))")

    -- Errors, reported where the function is defined
    , ("a pattern must bind something",           failsWith "binds nothing"
                                                            "(define/procedure f ((1 2)) 1) (document g (:r 1))")
    , ("a name is bound once",                    failsWith "bound more than once"
                                                            "(define/procedure f (a a) a) (document g (:r (f 1 2)))")
    , ("a hole cannot reuse a parameter's name",  failsWith "bound more than once"
                                                            "(document g (let ($f (fn (a (?a)) a)) (:r 1)))")
    , ("a hole in a call is a malformed pattern", failsWith "MalformedPattern"
                                                            "(define/procedure f ((?a (g ?b))) a) (document g (:r (f (1 2))))")
    , ("placeholders leave parameters alone",     failsWith "MalformedPattern"
                                                            "(document g (let ($f (fn ((g ?b)) b)) (:r (f 1))))")
    , ("a $name is not a parameter",              failsWith "A fn is written"
                                                            "(document g (let ($f (fn ($x) x)) (:r (f 1))))")
    ]


-- (with base item ...) is base with items written over it, layered as an inlay is, and
-- (-> x step ...) threads a value through steps, each receiving the value before it. Both are
-- rewritten by Canon before evaluation.
threading :: Group
threading = Group "Functions: with and -> build a value step by step"
    [ ("with adds attribute pairs",               compilesToJSON (base <> "(document g (:r (with (base) :_label \"L\")))")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"T\", \"_label\": \"L\"}}")
    , ("a written attribute pair wins",           compilesToJSON (base <> "(document g (:r (with (base) :type \"Mine\")))")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"Mine\"}}")
    , ("with extends an array",                   compilesToJSON "(document g (:r (with (1 2) 3 4)))"
                                                                 "{\"r\": [1, 2, 3, 4]}")
    , ("with nothing to add is the value",        compilesToJSON (base <> "(document g (:r (with (base))))")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"T\"}}")
    , ("with can add a context",                  compilesToJSON (base <> "(document g (:r (with (base) :context \"https://a.org/c.json\")))")
                                                                 "{\"r\": {\"@context\": \"https://a.org/c.json\", \"id\": \"1\", \"type\": \"T\"}}")

    -- Each step receives the value as its first argument, or where a hole marks it
    , ("-> threads with",                         compilesToJSON (base <> "(document g (:r (-> (base) (with :type \"Mine\") (with :_label \"L\"))))")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"Mine\", \"_label\": \"L\"}}")
    , ("a bare name is called with the value",    compilesToJSON "(define/procedure wrap (r) (array r)) (document g (:r (-> 1 wrap)))"
                                                                 "{\"r\": [1]}")
    , ("the value goes first, or at the hole",    compilesToJSON "(document g (:r (-> 1 (- 10 ?)) :s (-> 1 (- 10))))"
                                                                 "{\"r\": 9, \"s\": -9}")
    , ("a fn step is called with the value",      compilesToJSON "(document g (:r (-> 1 (fn (x) (+ x 1)))))"
                                                                 "{\"r\": 2}")
    , ("(-> ? ...) is a function",                compilesToJSON "(document g (let ($f (-> ? (+ 1) (* 2))) (:r (f 3))))"
                                                                 "{\"r\": 8}")
    , ("which can be mapped",                     compilesToJSON "(document g (:r (map ((:a 1) (:a 2)) (-> ? (with :seen true)))))"
                                                                 "{\"r\": [{\"a\": 1, \"seen\": true}, {\"a\": 2, \"seen\": true}]}")
    , ("pipelines nest",                          compilesToJSON "(document g (:r (-> (-> 1 (+ 1)) (* 10))))"
                                                                 "{\"r\": 20}")
    , ("special forms are steps too",             compilesToJSON "(document g (:r (-> (:a 1) (get a)) :s (-> 5 (case ((gt 3) \"big\") (otherwise \"small\")))))"
                                                                 "{\"r\": 1, \"s\": \"big\"}")
    , ("a pipeline of no steps is its value",     compilesToJSON "(document g (:r (-> 1)))"
                                                                 "{\"r\": 1}")
    , ("a pipeline builds a Linked Art record",   compilesToJSON ( "(define/procedure core (id type label) (:id #uri id :type type :_label label)) "
                                                                <> "(define/procedure aat (id label) (core (+ \"http://vocab.getty.edu/aat/\" id) \"Type\" label)) "
                                                                <> "(define/procedure classified (r t) (with r :classified_as (array t))) "
                                                                <> "(define/procedure named (r n) (with r :identified_by (array (:type \"Name\" :content n)))) "
                                                                <> "(document g (-> (core \"https://linked.art/example/place/amsterdam/1\" \"Place\" \"Amsterdam\") "
                                                                <> "(with :context \"https://linked.art/ns/v1/linked-art.json\") "
                                                                <> "(classified (aat \"300008389\" \"City\")) (named \"Amsterdam\")))" )
                                                                 ( "{\"@context\": \"https://linked.art/ns/v1/linked-art.json\", \"id\": \"https://linked.art/example/place/amsterdam/1\", \"type\": \"Place\", \"_label\": \"Amsterdam\", "
                                                                <> "\"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300008389\", \"type\": \"Type\", \"_label\": \"City\"}], "
                                                                <> "\"identified_by\": [{\"type\": \"Name\", \"content\": \"Amsterdam\"}]}" ))

    -- Errors
    , ("a step receives one value",               failsWith "IncorrectArity"
                                                            "(document g (:r (-> 1 (+ ? ?))))")
    , ("a step that is not a function",           failsWith "a function to call"
                                                            "(document g (:r (-> 1 (:a 2))))")
    , ("-> needs a value",                        failsWith "-> is written (-> value step ...)"
                                                            "(document g (:r (->)))")
    , ("with needs a value",                      failsWith "with is written (with value :key value ...)"
                                                            "(document g (:r (with)))")
    , ("with cannot be a function name",          failsWith "'with' is read by its syntax before any name is bound"
                                                            "(define/procedure with (x) x) (document g (:r 1))")
    , ("-> cannot be a function name",            failsWith "'->' is read by its syntax before any name is bound"
                                                            "(define/procedure -> (x) x) (document g (:r 1))")
    ]
    where
    base = "(define/procedure base () (:id \"1\" :type \"T\")) "


-- (adjoin base item ...) is with's dual: where with sets a key, adjoin adds to the key's set
-- of values, a value unless it is already there. Rewritten by Canon into %adjoin, which
-- decides by the evaluated base whether it adds attribute pairs to a record or elements to
-- an array.
adjoining :: Group
adjoining = Group "Functions: adjoin adds to a property's set of values"
    [ ("a key not there holds the value",         compilesToJSON "(document g (:r (adjoin (:t \"X\") :k 1)))"
                                                                 "{\"r\": {\"t\": \"X\", \"k\": [1]}}")
    , ("a single value becomes a set",            compilesToJSON "(document g (:r (adjoin (:k 1) :k 2)))"
                                                                 "{\"r\": {\"k\": [1, 2]}}")
    , ("a list adds its elements",                compilesToJSON "(document g (:r (adjoin (:k (1)) :k (array 2 3))))"
                                                                 "{\"r\": {\"k\": [1, 2, 3]}}")
    , ("a value already there is not added",      compilesToJSON "(document g (:r (adjoin (:k (1 2)) :k 2)))"
                                                                 "{\"r\": {\"k\": [1, 2]}}")
    , ("the values there are kept as they are",   compilesToJSON "(document g (:r (adjoin (:k (1 1)) :k (1 3))))"
                                                                 "{\"r\": {\"k\": [1, 1, 3]}}")
    , ("a key keeps its place, a new one is last", compilesToJSON "(document g (:r (adjoin (:a 1 :k 2 :z 3) :k 4 :new 5)))"
                                                                 "{\"r\": {\"a\": 1, \"k\": [2, 4], \"z\": 3, \"new\": [5]}}")
    , ("records are compared by value",           compilesToJSON "(document g (:r (adjoin (:k ((:id \"a\"))) :k (:id \"a\") :k2 1)))"
                                                                 "{\"r\": {\"k\": [{\"id\": \"a\"}], \"k2\": [1]}}")
    , ("an array adds elements not there",        compilesToJSON "(document g (:r (adjoin (1 2) 2 3)))"
                                                                 "{\"r\": [1, 2, 3]}")
    , ("an inlay's attribute pairs are adjoined", compilesToJSON "(document g (:r (adjoin (:k (1)) (inlay (:k 2 :j 3)))))"
                                                                 "{\"r\": {\"k\": [1, 2], \"j\": [3]}}")
    , ("a context is layered, as with's",         compilesToJSON "(document g (adjoin (:k 1 :context \"https://linked.art/ns/v1/linked-art.json\") :k 2 :context \"https://e.org/c.json\"))"
                                                                 "{\"@context\": [\"https://linked.art/ns/v1/linked-art.json\", \"https://e.org/c.json\"], \"k\": [1, 2]}")
    , ("adjoin with nothing to add is the value", compilesToJSON "(document g (:r (adjoin (:k 1))))"
                                                                 "{\"r\": {\"k\": 1}}")
    , ("adjoining twice is adjoining once",       compilesToJSON "(document g (:r (adjoin (adjoin (:k 1) :k 2) :k 2)))"
                                                                 "{\"r\": {\"k\": [1, 2]}}")
    , ("with after adjoin sets the key",          compilesToJSON "(document g (:r (with (adjoin (:k 1) :k 2) :k 3)))"
                                                                 "{\"r\": {\"k\": 3}}")
    , ("adjoin after with adds to it",            compilesToJSON "(document g (:r (adjoin (with (:k 0) :k 1) :k 2)))"
                                                                 "{\"r\": {\"k\": [1, 2]}}")

    -- A step, and a function by the placeholder rule
    , ("-> threads adjoin with with",             compilesToJSON "(document g (:r (-> (:t \"X\") (with :_label \"L\") (adjoin :k 1) (adjoin :k 1 :k2 2))))"
                                                                 "{\"r\": {\"t\": \"X\", \"_label\": \"L\", \"k\": [1], \"k2\": [2]}}")
    , ("(-> ? (adjoin ...)) can be mapped",       compilesToJSON "(document g (:r (map ((:k 1) (:j 2)) (-> ? (adjoin :k 9)))))"
                                                                 "{\"r\": [{\"k\": [1, 9]}, {\"j\": 2, \"k\": [9]}]}")
    , ("a pipeline builds a Linked Art record",   compilesToJSON ( "(define/procedure aat (id label) (:id #uri (+ \"http://vocab.getty.edu/aat/\" id) :type \"Type\" :_label label)) "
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
                                                              "(document g (:r (adjoin (:k 1) 5)))")
    , ("attribute pairs cannot be adjoined to an array", failsWith "elements to adjoin to an Array"
                                                                   "(document g (:r (adjoin (1 2) :k 5)))")
    , ("the base is a record or an array",        failsWith "a Record or an Array to adjoin to"
                                                            "(document g (:r (adjoin 5 :k 1)))")
    , ("a function cannot be compared",           failsWith "values adjoin can compare"
                                                            "(document g (:r (len (adjoin (array (fn (x) x)) 1))))")
    , ("an error in a value is reported",         failsWith "a Number + a String"
                                                            "(document g (:r (adjoin (:k 1) :k (+ 1 \"a\"))))")
    , ("a key is written once, as in with",       failsWith "The key 'k' is written twice"
                                                            "(document g (:r (adjoin (:k 1) :k 2 :k 3)))")
    , ("adjoin needs a value",                    failsWith "adjoin is written (adjoin value :key value ...)"
                                                            "(document g (:r (adjoin)))")
    , ("adjoin cannot be a function name",        failsWith "'adjoin' is read by its syntax before any name is bound"
                                                            "(define/procedure adjoin (x) x) (document g (:r 1))")
    ]


-- A name of a function of no parameters, written as a value, is its result: Ouro has no
-- effects, so the function cannot be told from its value. At the head of a call it is the
-- function, so (c) still calls it.
constants :: Group
constants = Group "Functions: a function of no parameters, named, is its value"
    [ ("a constant is its value",                 compilesToJSON "(define/procedure c () 1) (document g (:r c))"
                                                                 "{\"r\": 1}")
    , ("and (c) still calls it",                  compilesToJSON "(define/procedure c () 1) (document g (:a c :b (c)))"
                                                                 "{\"a\": 1, \"b\": 1}")
    , ("in an array",                             compilesToJSON "(define/procedure c () 1) (document g (:r (array c 2)))"
                                                                 "{\"r\": [1, 2]}")
    , ("as an argument",                          compilesToJSON "(define/procedure c () (:a 1)) (define/procedure f #record (#record r) (with r :b 2)) (document g (:r (f c)))"
                                                                 "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("added by adjoin",                         compilesToJSON "(define/procedure c () 1) (document g (adjoin (:k 0) :k c))"
                                                                 "{\"k\": [0, 1]}")
    , ("under a property",                        compilesToJSON "(define/procedure c () 1) (document g (:r #number c))"
                                                                 "{\"r\": 1}")
    , ("a let-bound fn of no parameters",         compilesToJSON "(document g (let ($c (fn () 2)) (:a c :b (c))))"
                                                                 "{\"a\": 2, \"b\": 2}")
    , ("one inside a function is evaluated for each call", compilesToJSON "(define/procedure mint (x) (let ($k (fn () x)) k)) (document g (:a (mint 1) :b (mint 2)))"
                                                                 "{\"a\": 1, \"b\": 2}")
    , ("a constant named again is the same value", compilesToJSON "(define/procedure c () (:n 1)) (define/procedure f (x) (:in x :again c)) (document g (:a c :b (f c) :d (c)))"
                                                                 "{\"a\": {\"n\": 1}, \"b\": {\"in\": {\"n\": 1}, \"again\": {\"n\": 1}}, \"d\": {\"n\": 1}}")
    , ("define/constant writes one",              compilesToJSON "(define/constant c (:n 1)) (document g (:a c :b (c)))"
                                                                 "{\"a\": {\"n\": 1}, \"b\": {\"n\": 1}}")
    , ("with a return type and a doc",            compilesToJSON "(define/constant c #string (doc \"A name.\") \"a\") (document g (:r c))"
                                                                 "{\"r\": \"a\"}")
    , ("whose return type is checked",            failsWith "expectedRefinement = \"Text\""
                                                            "(define/constant c #string 1) (document g (:r c))")
    , ("a define/procedure of no parameters warns", warnsWith "The procedure 'c' takes no parameters, so it is a constant"
                                                            "(define/procedure c () 1) (document g (:r c))")
    , ("suggesting define/constant",              warnsWith "Perhaps define it as one: let c = value."
                                                            "(define/procedure c () 1) (document g (:r c))")
    , ("as it does with a return type",           warnsWith "The procedure 'c' takes no parameters"
                                                            "(define/procedure c #string () \"a\") (document g (:r c))")
    , ("a define/procedure of parameters does not", compilesWithoutWarnings "(define/procedure f (x) x) (document g (:r (f 1)))")
    , ("nor does a fn of none",                   compilesWithoutWarnings "(document g (:r (let ($h (fn () 1)) (h))))")
    , ("a name that begins with defn/const is a name", failsWith "'defn/constant' cannot begin a form at the top level"
                                                            "(defn/constant c 1) (document g (:r 1))")

      -- define/procedure, define/refinement and define/constant replace defn, defn/property and
      -- defn/const; each old form is an error that names its new one
    , ("defn is now define/procedure",            failsWith "defn is now define/procedure: (define/procedure name (args) body)"
                                                            "(defn f (x) x) (document g (:r 1))")
    , ("defn/const is now define/constant",       failsWith "defn/const is now define/constant: (define/constant name value)"
                                                            "(defn/const c 1) (document g (:r 1))")
    , ("defn/property is now define/refinement",  failsWith "defn/property is now define/refinement: (define/refinement name (<x "
                                                            "(defn/property p (#record r) true) (document g (:r 1))")
    , ("at the old word",                         failsWith "line 1, col 2"
                                                            "(defn f (x) x) (document g (:r 1))")
    , ("define on its own is not a definition",   failsWith "'define' is not a definition: say what is defined, with define/procedure, define/refinement or define/constant"
                                                            "(define f (x) x) (document g (:r 1))")
    , ("nor is define of another kind",           failsWith "'define/graph' is not a definition"
                                                            "(define/graph g (:r 1))")
    , ("define/property is of another kind",      failsWith "'define/property' is not a definition: say what is defined, with define/procedure, define/refinement or define/constant"
                                                            "(define/property p (#record r) true) (document g (:r 1))")
    , ("a name that begins with define is a name", compilesToJSON "(define/procedure defined-thing () 3) (document g (:r defined-thing))"
                                                                 "{\"r\": 3}")
    , ("one constant from another",               compilesToJSON "(define/procedure a () 1) (define/procedure b () (+ a 1)) (document g (:r b))"
                                                                 "{\"r\": 2}")
    , ("an imported constant",                    compilesToJSON "(import linked-art/vocab) (document g (:r vocab/artwork))"
                                                                 "{\"r\": {\"id\": \"http://vocab.getty.edu/aat/300133025\", \"type\": \"Type\", \"_label\": \"Artwork\"}}")
    , ("a fn of no parameters not named stays a function", failsWith "a procedure"
                                                                     "(document g (:r (case 1 (otherwise (fn () 3)))))")

      -- It is called as (c) is
    , ("its return type is checked",              failsWith "expectedRefinement = \"Text\""
                                                            "(define/procedure c #string () 1) (document g (:r c))")
    , ("an error in its body is reported there",  importsFailAt "TYP0000" ("inline-test", 1, 24) ["a Number + a String"] []
                                                                 "(define/procedure c () (+ 1 \"a\")) (document g (:r c))")
    , ("a constant naming itself is recursion",   failsWith "might never finish"
                                                            "(define/procedure a () a) (document g (:r a))")
    , ("as are two naming each other",            failsWith "might never finish"
                                                            "(define/procedure a () b) (define/procedure b () a) (document g (:r a))")

      -- What it costs: a function of no parameters cannot be passed as a function
    , ("arguments to a constant are an error",    failsWith "It is called (c)."
                                                            "(define/procedure c () 1) (document g (:r (c 1)))")
    , ("-> calls a constant with the value",      failsWith "It is called (c)."
                                                            "(define/procedure c () 1) (document g (:r (-> 5 c)))")
    , ("map receives its value",                  failsWith "a function to map with"
                                                            "(define/procedure c () 1) (document g (:r (map (1 2) c)))")
    , ("a constant is not #function",             compilesToJSON "(define/procedure c () 1) (document g (:a (satisfies c #function) :b (satisfies c #number)))"
                                                                 "{\"a\": false, \"b\": true}")
    , ("passed on, it is its value",              failsWith "is a Record, not a function"
                                                            "(define/procedure mk () (:v 1)) (define/procedure call (make) (make)) (document g (:r (call mk)))")
    ]


-- A function is documented with one (doc "...") among the direct elements of its body,
-- before or after its result. It is kept with the function and never evaluated, and a
-- doc anywhere else is reported when the file is parsed.
documentation :: Group
documentation = Group "Functions: a body can hold one (doc ...)"
    [ ("a doc before the result",                 compilesLike "(define/procedure one! () (doc \"One.\") 1) (document g (:r (one!)))"
                                                               "(document g (:r 1))")
    , ("a doc after the result",                  compilesLike "(define/procedure one! () 1 (doc \"One.\")) (document g (:r (one!)))"
                                                               "(document g (:r 1))")
    , ("a doc with a signature",                  compilesLike "(define/procedure inc! #number (#number n) (doc \"Adds one.\") (+ n 1)) (document g (:r (inc! 1)))"
                                                               "(document g (:r 2))")
    , ("the doc is kept with the function",       documents "(define/procedure one! () (doc \"One.\") 1) (document g (:r (one!)))" "one!" (Just "One."))
    , ("so is a doc after the result",            documents "(define/procedure one! () 1 (doc \"One.\")) (document g (:r (one!)))" "one!" (Just "One."))
    , ("a function without one has none",         documents "(define/procedure one! () 1) (document g (:r (one!)))" "one!" Nothing)

    -- One doc, a single string, directly in a definition's body
    , ("two docs are an error",                   failsWith "is documented more than once"
                                                            "(define/procedure one! () (doc \"One.\") (doc \"Uno.\") 1) (document g (:r (one!)))")
    , ("a doc that is not a string is an error",  failsWith "is not a single string"
                                                            "(define/procedure one! () (doc 1) 1) (document g (:r (one!)))")
    , ("a doc of two strings is an error",        failsWith "is not a single string"
                                                            "(define/procedure one! () (doc \"One\" \"Uno\") 1) (document g (:r (one!)))")
    , ("a doc inside the result is an error",     failsWith "'doc' belongs directly in the body of a definition"
                                                            "(define/procedure one! () (:r 1 :d (doc \"One.\"))) (document g (:r (one!)))")
    , ("even in a function never called",         failsWith "'doc' belongs directly in the body of a definition"
                                                            "(define/procedure one! () (:r 1 :d (doc \"One.\"))) (document g (:r 1))")
    , ("a doc in a fn is an error",               failsWith "'doc' belongs directly in the body of a definition"
                                                            "(define/procedure one! () (let ($f (fn () (doc \"F.\") 1)) (f))) (document g (:r (one!)))")
    , ("a doc in a graph is an error",            failsWith "'doc' belongs directly in the body of a definition"
                                                            "(document g (:r 1 :d (doc \"A graph.\")))")
    , ("doc cannot be a function name",           failsWith "'doc' is read by its syntax before any name is bound"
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
    [ ("a property is defined and asked",         compilesToJSON "(define/refinement titled (#record r) (has r _label)) (document g (:a <(:_label \"A\") ∈ titled> :b <(:x 1) ∈ titled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("it is a function of the property kind",   withTests 1 . property $
                                                      fmap kindOf (tokenize "t.ouro" "(define/refinement titled (#record r) (has r _label)) (define/procedure f (x) x)" >>= parseModule)
                                                      === Right (Just "property", Just "procedure"))

      -- Its result is #boolean, never written
    , ("its body must be Boolean",                failsWith "expectedRefinement = \"Boolean\", actualRefinement = \"Number\""
                                                            "(define/refinement p (#number n) n) (document g (:r <1 ∈ p>))")
    , ("it is reported at the body",              failsWith "line 1, col 34"
                                                            "(define/refinement p (#number n) n) (document g (:r <1 ∈ p>))")
    , ("it has no return type",                   failsWith "A refinement always answers true or false, so it has no return type."
                                                            "(define/refinement p #boolean (#number n) true) (document g (:r 1))")
    , ("which is reported at the type",           failsWith "line 1, col 22"
                                                            "(define/refinement p #boolean (#number n) true) (document g (:r 1))")

      -- One parameter, with a contract that is not function
    , ("a parameter has a type",                  failsWith "The parameter 'n' of the refinement 'P' has no type."
                                                            "(define/refinement p (n) true) (document g (:r 1))")
    , ("a pattern parameter too",                 failsWith "The pattern parameter of the refinement 'P' has no type."
                                                            "(define/refinement p ((?a ?b)) true) (document g (:r 1))")
    , ("which can be written before it",          compilesToJSON "(define/refinement same (#array (?a ?b)) (eq a b)) (document g (:a <(1 1) ∈ same> :b <(1 2) ∈ same>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("the contract is never #function",         failsWith "A refinement's subject cannot be function, which names procedures and refinements together."
                                                            "(define/refinement p (#function f) true) (document g (:r 1))")
    , ("which is reported at the contract",       failsWith "line 1, col 23"
                                                            "(define/refinement p (#function f) true) (document g (:r 1))")
    , ("a subject is written apart from its arguments", failsWith "A refinement's subject is written apart from its arguments."
                                                            "(define/refinement p (#number a #number b) true) (document g (:r 1))")
    , ("and is never missing",                    failsWith "A refinement's subject is written apart from its arguments."
                                                            "(define/refinement p () true) (document g (:r 1))")

      -- Otherwise it is a function as any other
    , ("it can ask itself, going down",           compilesToJSON "(define/refinement labelled (#record r) (and (has r _label) (forall (get-or r () part) (fn (p) <p ∈ labelled>)))) (document g (:a <(:_label \"A\" :part ((:_label \"B\"))) ∈ labelled> :b <(:_label \"A\" :part ((:x 1))) ∈ labelled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("it shares the defn's namespace",          failsWith "defined more than once"
                                                            "(define/procedure titled (x) 1) (define/refinement titled (#record r) true) (document g (:r 1))")
    , ("it keeps a doc",                          documented "(define/refinement titled (#record r) (doc \"Has a label.\") (has r _label))" "titled" (Just "Has a label."))
    , ("a warning names it a refinement",         warnsWith "The refinement 'Titled' is not named in kebab-case"
                                                            "(define/refinement Titled (#record r) true) (document g (:r <(:a 1) ∈ Titled>))")
    , ("as when it replaces a built-in",          warnsWith "The refinement 'Len' replaces ouro/prelude's 'Len'"
                                                            "(define/refinement len (#array xs) true) (document g (:r 1))")
    , ("one without a doc is a warning",          warnsWith "The refinement 'Titled' has no doc"
                                                            "(define/refinement titled (#record r) (has r _label)) (document g (:r 1))")
    , ("one with a doc is not",                   compilesWithoutWarnings "(define/refinement titled <r ⊢ (record <_label ↦ value>)> (doc \"Has a label.\")) (document g (:r 1))")

      -- Written with a binder, a refinement keeps every rule
    , ("a binder gives it its contract",          compilesToJSON "(define/refinement titled (<r ⊢ record>) (has r _label)) (document g (:a <(:_label \"A\") ∈ titled> :b <(:x 1) ∈ titled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("a pattern binder too",                    compilesToJSON "(define/refinement same (<(?a ?b) ⊢ array>) (eq a b)) (document g (:a <(1 1) ∈ same> :b <(1 2) ∈ same>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("⊢ gives it no return type",               failsWith "A refinement always answers true or false, so it has no return type."
                                                            "(define/refinement p ⊢ boolean (<n ⊢ number>) true) (document g (:r 1))")
    , ("and a binder of function is refused",     failsWith "A refinement's subject cannot be function, which names procedures and refinements together."
                                                            "(define/refinement p (<f ⊢ function>) true) (document g (:r 1))")

      -- Its arguments, written in a list after its subject, are given where it is asked
    , ("a refinement takes arguments",            compilesToJSON "(define/refinement above <x ⊢ number> (<n ⊢ number>) (doc \"d\") (gt x n)) (document g (:a <3 ∈ (above 1)> :b <1 ∈ (above 3)>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("a refinement of none writes no list",     failsWith "A refinement of no arguments writes none: the subject alone"
                                                            "(define/refinement p <n ⊢ number> () true) (document g (:r 1))")
    , ("an argument is never a procedure",        failsWith "An argument of the refinement 'P' is data or a refinement, never procedure."
                                                            "(define/refinement p <n ⊢ number> (<f ⊢ procedure>) true) (document g (:r 1))")
    , ("which is reported at its type",           failsWith "line 1, col 41"
                                                            "(define/refinement p <n ⊢ number> (<f ⊢ procedure>) true) (document g (:r 1))")
    , ("nor a function",                          failsWith "An argument of the refinement 'P' is data or a refinement, never function."
                                                            "(define/refinement p <n ⊢ number> (<f ⊢ function>) true) (document g (:r 1))")
    , ("nor a pattern",                           failsWith "An argument of the refinement 'P' is named, never a pattern."
                                                            "(define/refinement p <n ⊢ number> (<(?a ?b) ⊢ array>) true) (document g (:r 1))")
    , ("arguments without types are explained",   failsWith "If (kind source) are its arguments, each needs a type"
                                                            "(define/refinement p <r ⊢ record> (kind source) (doc \"d\") true) (document g (:r 1))")

      -- In its subject's type and its body, an argument given a refinement is a type, and one
      -- given data a value, written as a relation's argument
    , ("a vector is defined",                     compilesToJSON "(define/refinement vector <xs ⊢ (∩ (array p) (size n))> (<p ⊢ refinement> <n ⊢ number>) (doc \"A sequence of n elements, each in p.\")) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("a refinement argument is asked in the body", compilesToJSON "(define/refinement in-it <x ⊢ number> (<p ⊢ refinement>) (doc \"d\") <x ∈ p>) (document g (:r 1))"
                                                                    "{\"r\": 1}")
    , ("a value argument is a relation's",        compilesToJSON "(define/refinement after <x ⊢ (gt n)> (<n ⊢ number>) (doc \"d\")) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("and a type as its singleton",             compilesToJSON "(define/refinement p <xs ⊢ (array n)> (<n ⊢ number>) (doc \"d\")) (document g (:a <(make array 3 3) ∈ (p 3)> :b <(make array 3 4) ∈ (p 3)>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("and a refinement argument never a value", failsWith "A relation's argument in a type is a value written: (gt 1600)."
                                                            "(define/refinement p <x ⊢ (gt q)> (<q ⊢ refinement>) (doc \"d\")) (document g (:r 1))")
    , ("a misspelt argument has the nearest",     failsWith "Perhaps you meant 'year'."
                                                            "(define/refinement p <x ⊢ (gt yeer)> (<year ⊢ number>) (doc \"d\")) (document g (:r 1))")
    , ("a procedure's refinement parameter is a type", compilesToJSON "(define/procedure f (<p ⊢ refinement>) <1 ⊢ p>) (document g (:r 1))"
                                                                      "{\"r\": 1}")
    , ("and any other of its parameters a singleton", compilesToJSON "(define/procedure f (<n ⊢ number>) <1 ⊢ n>) (document g (:r (f 1)))"
                                                                     "{\"r\": 1}")
    , ("which another value is not in",           failsWith "RefinementFailed"
                                                            "(define/procedure f (<n ⊢ number>) <1 ⊢ n>) (document g (:r (f 2)))")

      -- Applied in a type, a refinement is given as many arguments as it takes, each by its slot:
      -- a refinement slot any type, a literal its singleton; a data slot a value
    , ("a refinement is applied in a type",       compilesToJSON (vector <> "(define/procedure f (<rgb ⊢ (vector number 3)>) rgb) (document g (:r 1))")
                                                                 "{\"r\": 1}")
    , ("a literal fills a refinement slot",       compilesToJSON (vector <> "(define/procedure f (<rgb ⊢ (vector (∪ \"red\" \"blue\") 2)>) rgb) (document g (:r 1))")
                                                                 "{\"r\": 1}")
    , ("it is given all its arguments",           failsWith "IncorrectArity {nameOfFunc = \"vector\", expectNoArgs = 3, actualNoArgs = 2}"
                                                            (vector <> "(define/procedure f (<rgb ⊢ (vector number)>) rgb) (document g (:r 1))"))
    , ("a data slot takes a value",               failsWith "The argument 'n' of the refinement 'Vector' is a value written"
                                                            (vector <> "(define/procedure f (<rgb ⊢ (vector number text)>) rgb) (document g (:r 1))"))
    , ("a refinement slot's names are resolved",  failsWith "Unknown refinement: Colour"
                                                            (vector <> "(define/procedure f (<rgb ⊢ (vector colour 3)>) rgb) (document g (:r 1))"))
    , ("arguments are passed through",            compilesToJSON (vector <> "(define/refinement same <xs ⊢ (vector q m)> (<q ⊢ refinement> <m ⊢ number>) (doc \"d\")) (document g (:r 1))")
                                                                 "{\"r\": 1}")
    , ("a data argument to a refinement slot is its singleton", compilesToJSON (vector <> "(define/refinement same <xs ⊢ (vector m 3)> (<m ⊢ number>) (doc \"d\")) (document g (:a <(make array 2 2 2) ∈ (same 2)> :b <(make array 2 2 3) ∈ (same 2)>))")
                                                                              "{\"a\": true, \"b\": false}")
    , ("applied to itself, it must go down",      failsWith "a terminating function call"
                                                            "(define/refinement loops <x ⊢ (loops p)> (<p ⊢ refinement>) (doc \"d\")) (document g (:r 1))")
    , ("as into its elements",                    compilesToJSON "(define/refinement nested <xs ⊢ (array (nested p))> (<p ⊢ refinement>) (doc \"d\")) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("a binder is named apart from the arguments", failsWith "The parameter 'p' is bound more than once."
                                                               "(define/refinement r <xs ⊢ <0 ↦ ?p>> (<p ⊢ refinement>) (doc \"d\")) (document g (:r 1))")

      -- Checked, a refinement applied is its subject's type with its arguments put in place, and
      -- its body run with them bound; each argument in its parameter's type first
    , ("an applied refinement is checked",        compilesToJSON (vector <> "(document g (:a <(make array 1 2 3) ∈ (vector number 3)> :b <(make array 1 2) ∈ (vector number 3)> :c <(make array \"a\" \"b\" \"c\") ∈ (vector number 3)>))")
                                                                 "{\"a\": true, \"b\": false, \"c\": false}")
    , ("outside it, its doc is the rule",         failsWith "A sequence of n elements, each in p."
                                                            (vector <> "(define/procedure f (<rgb ⊢ (vector number 3)>) rgb) (document g (:r (f (make array 1 2))))"))
    , ("named as applied",                        failsWith "expectedRefinement = \"Vector Number 3\""
                                                            (vector <> "(define/procedure f (<rgb ⊢ (vector number 3)>) rgb) (document g (:r (f (make array 1 2))))"))
    , ("an argument outside its slot is an error", failsWith "stepPart = Given \"vector\" 3"
                                                             (vector <> "(define/constant two ⊢ text \"two\") (document g (:a <(make array 1 2) ∈ (vector number two)>))"))
    , ("refused before, where a value is written", failsWith "The argument 'n' of the refinement 'Vector' is given \\\"three\\\", which is never in its type, Number."
                                                             (vector <> "(define/procedure f (<x ⊢ (vector number \"three\")>) x) (document g (:r 1))"))
    , ("through a refinement its slot names",     failsWith "is given 9, which is never in its type, Short."
                                                            "(define/refinement short <n ⊢ (lt 5)> (doc \"d\")) (define/refinement r <xs ⊢ array> (<n ⊢ short>) (doc \"d\")) (define/procedure f (<x ⊢ (r 9)>) x) (document g (:r 1))")
    , ("the lattice reads it, its arguments in place", warnsWith "The type Vector Number 3 ∩ Text holds no value"
                                                                 (vector <> "(define/procedure f (<x ⊢ (∩ (vector number 3) text)>) x) (document g (:r 1))"))
    , ("a constant is a value given",             compilesToJSON (vector <> "(define/constant width ⊢ number 2) (document g (:a <(make array 1 2) ∈ (vector number width)> :b <3 ∈ (gt width)> :c <1 ∈ (gt width)>))")
                                                                 "{\"a\": true, \"b\": true, \"c\": false}")
    , ("arguments passed through are checked",    compilesToJSON (vector <> "(define/refinement same <xs ⊢ (vector q m)> (<q ⊢ refinement> <m ⊢ number>) (doc \"d\")) (document g (:a <(make array \"x\" \"y\") ∈ (same text 2)> :b <(make array 1 2) ∈ (same text 2)>))")
                                                                 "{\"a\": true, \"b\": false}")
    , ("a refinement argument is asked in its body", compilesToJSON (inIt <> "(document g (:a <3 ∈ (in-it number)> :b <\"x\" ∈ (in-it number)> :c <\"red\" ∈ (in-it (∪ \"red\" \"blue\"))>))")
                                                                    "{\"a\": true, \"b\": false, \"c\": true}")
    , ("as a refinement of the module given",     compilesToJSON (small <> inIt <> "(document g (:a <2 ∈ (in-it small)> :b <5 ∈ (in-it small)>))")
                                                                 "{\"a\": true, \"b\": false}")
    , ("by an argument of its name",              compilesToJSON (small <> "(define/refinement in-it <x ⊢ number> (<small ⊢ refinement>) (doc \"d\") <x ∈ small>) (document g (:a <2 ∈ (in-it small)> :b <5 ∈ (in-it small)>))")
                                                                 "{\"a\": true, \"b\": false}")
    , ("and never called with it as a value",     failsWith "'In-It' is a refinement, a set of values, and never called."
                                                            (small <> inIt <> "(document g (:a (in-it 2 small)))"))
    , ("the error asking it instead, its argument a type", failsWith "Perhaps ask it: 2 \\8712 In-It Small."
                                                            (small <> inIt <> "(document g (:a (in-it 2 small)))"))

      -- Russell's refinement: a subject typed refinement is a type in its body, asked of itself,
      -- never in its signature; a refinement asked of itself goes down into nothing, and is refused
    , ("a refinement subject is asked of itself", compilesWithoutWarnings (russell <> "(document g (:r 1))"))
    , ("so is half a body, the other half a type", compilesWithoutWarnings (small <> "(define/refinement mixed <r ⊢ refinement> (doc \"d\") (and <r ∈ small> (not <r ∈ r>))) (document g (:r 1))"))
    , ("a data subject is its singleton, so in itself", compilesToJSON "(define/refinement r <x ⊢ number> (doc \"d\") <x ∈ x>) (document g (:r <5 ∈ r>))"
                                                                       "{\"r\": true}")
    , ("a refinement given another asks it",      compilesToJSON (small <> "(define/refinement asks <r ⊢ refinement> (<p ⊢ refinement>) (doc \"d\") <r ∈ p>) (document g (:a <small ∈ (asks refinement)> :b <small ∈ (asks small)>))")
                                                                 "{\"a\": true, \"b\": false}")
    , ("Russell's refinement holds another",      compilesToJSON (small <> russell <> "(document g (:a <small ∈ russell>))")
                                                                 "{\"a\": true}")
    , ("and is refused asked of itself",          failsWith "a refinement asked of itself"
                                                            (russell <> "(document g (:a <russell ∈ russell>))"))
    , ("called on itself, refused as any call",   failsWith "'Russell' is a refinement, a set of values, and never called."
                                                            (russell <> "(document g (:a (russell russell)))"))
    , ("as is one affirming it, though no paradox", failsWith "a refinement asked of itself"
                                                              "(define/refinement self <r ⊢ refinement> (doc \"d\") <r ∈ r>) (document g (:a <self ∈ self>))")
    , ("which, asked of another, is run",         compilesToJSON (small <> "(define/refinement self <r ⊢ refinement> (doc \"d\") <r ∈ r>) (document g (:a <small ∈ self>))")
                                                                 "{\"a\": false}")
    , ("a subject's type never names it",         failsWith "The subject 'r' of the refinement 'R' is named in its own signature."
                                                            "(define/refinement r <r ⊢ (∖ refinement r)> (doc \"d\")) (document g (:r 1))")
    , ("nor a data subject's",                    failsWith "The subject 'x' of the refinement 'R' is named in its own signature."
                                                            "(define/refinement r <x ⊢ (∩ number x)> (doc \"d\")) (document g (:r 1))")
    , ("however deep",                            failsWith "is named in its own signature."
                                                            "(define/refinement r <r ⊢ (record <k ↦ (array r)>)> (doc \"d\")) (document g (:r 1))")
    , ("nor an argument's type",                  failsWith "is named in its own signature."
                                                            "(define/refinement r <r ⊢ refinement> (<x ⊢ r>) (doc \"d\")) (document g (:r 1))")
    , ("a body still a type still warns",         warnsWith "The body of the refinement 'R' is a type"
                                                            (small <> "(define/refinement r <x ⊢ number> (doc \"d\") <x ∈ small>) (document g (:r 1))"))

      -- Dependent signatures: a parameter's type names the parameters before it, as values, or as
      -- types those declared refinements; the result's type names any; nothing names one after it
    , ("a type names a parameter before it",      compilesToJSON "(define/procedure later ⊢ number (<n ⊢ number> <m ⊢ (gt n)>) (doc \"d\") m) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("the result's type any parameter",         compilesToJSON "(define/procedure above ⊢ (gt n) (<n ⊢ number>) (doc \"d\") (+ n 1)) (document g (:a (above 3)))"
                                                                 "{\"a\": 4}")
    , ("never one after it",                      failsWith "The type of the parameter 'm' names 'n', a parameter after it."
                                                            "(define/procedure early (<m ⊢ (gt n)> <n ⊢ number>) (doc \"d\") m) (document g (:r 1))")
    , ("nor its own",                             failsWith "The type of the parameter 'n' names it."
                                                            "(define/procedure own (<n ⊢ (gt n)>) (doc \"d\") n) (document g (:r 1))")
    , ("a refinement's arguments in order too",   compilesToJSON "(define/refinement r <x ⊢ data> (<n ⊢ number> <m ⊢ (gt n)>) (doc \"d\")) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("and never one after it",                  failsWith "The type of the parameter 'm' names 'n', a parameter after it."
                                                            "(define/refinement r <x ⊢ data> (<m ⊢ (gt n)> <n ⊢ number>) (doc \"d\")) (document g (:r 1))")
    , ("a value bound where a type is written",   compilesToJSON "(define/procedure f ⊢ number (<n ⊢ number>) (doc \"d\") (let ($limit 3) <n ⊢ (gt limit)>)) (document g (:a (f 5)))"
                                                                 "{\"a\": 5}")
    , ("but a fn bound so is no value",           failsWith "A relation's argument in a type is a value written"
                                                            "(define/procedure f ⊢ number (<n ⊢ number>) (doc \"d\") (let ($limit (fn (x) x)) <n ⊢ (gt limit)>)) (document g (:a (f 5)))")

      -- Called, an argument's type sees the arguments before it, and the caller's value sees
      -- none of them: each is checked where the call is written, its type where it is declared
    , ("an argument's type sees the one before it", compilesToJSON (later <> "(document g (:a (later 1 5)))")
                                                                   "{\"a\": 5}")
    , ("and is refused by it, its value shown",   failsWith "expectedRefinement = \"Gt 9\""
                                                            (later <> "(document g (:a (later 9 5)))"))
    , ("never by a caller's name for it",         compilesToJSON (later <> "(document g (let ($n 100) (:a (later 1 5))))")
                                                                 "{\"a\": 5}")
    , ("nor taken by one",                        failsWith "expectedRefinement = \"Gt 9\""
                                                            (later <> "(document g (let ($n 0) (:a (later 9 5))))"))
    , ("a caller's own assertion reads its own names", failsWith "expectedRefinement = \"Gt 10\""
                                                            (later <> "(document g (let ($n 10) (:a (later 1 <5 ⊢ (gt n)>))))"))
    , ("a refinement given as an argument types the next", compilesToJSON (small <> each <> "(document g (:a (each small (make array 1 2))))")
                                                                          "{\"a\": [1, 2]}")
    , ("and refuses what is not in it",           failsWith "expectedRefinement = \"Array P\""
                                                            (small <> each <> "(document g (:a (each small (make array 1 7))))"))
    , ("a refinement's arguments in order, called", compilesToJSON (ordered <> "(document g (let ($k 5) (:a <1 ∈ (r 1 k)>)))")
                                                                   "{\"a\": true}")
    , ("and refused in order",                    failsWith "expectedRefinement = \"Gt 9\""
                                                            (ordered <> "(document g (let ($k 5) (:a <1 ∈ (r 9 k)>)))"))

      -- A value named in a type is its singleton, a parameter's, a binding's or a constant's; and
      -- a later parameter's type sees the parts an earlier one's type binds
    , ("a parameter named as a type is its singleton", compilesToJSON (same <> "(document g (:a (same 3 3)))")
                                                                      "{\"a\": 3}")
    , ("refusing any other value",                failsWith "RefinementFailed"
                                                            (same <> "(document g (:a (same 3 4)))"))
    , ("a constant's too",                        compilesToJSON "(define/procedure three () (doc \"d\") 3) (define/procedure f ⊢ number (<n ⊢ three>) (doc \"d\") n) (document g (:a (f 3)))"
                                                                 "{\"a\": 3}")
    , ("a binding shadows a refinement, as its singleton", compilesToJSON (small <> "(document g (:r (let ($small 5) <5 ⊢ small>)))")
                                                                          "{\"r\": 5}")
    , ("but a record is no singleton",            failsWith "is a record, which is no singleton type"
                                                            "(define/procedure f ⊢ number (<r ⊢ record> <m ⊢ r>) (doc \"d\") 1) (document g (:a (f (make record :a 1) 1)))")
    , ("a later type sees an earlier one's binder", compilesToJSON (labelled <> "(document g (:a (f (make record :_label 2) (make array 1 2))))")
                                                                   "{\"a\": 1}")
    , ("and is refused by it",                    failsWith "expectedRefinement = \"Size 3\""
                                                            (labelled <> "(document g (:a (f (make record :_label 3) (make array 1 2))))"))
    , ("an earlier argument refused is refused",  failsWith "actualRefinement = \"a record without _label\""
                                                            (labelled <> "(document g (:a (f (make record :x 2) (make array 1 2))))"))
    , ("as the one error, never one in the type after it", failsWithout "size l"
                                                                         (labelled <> "(document g (:a (f (make record :x 2) (make array 1 2))))"))
    , ("never a binder after it",                 failsWith "names 'l', which a parameter after it binds."
                                                            "(define/procedure f ⊢ number (<s ⊢ (size l)> <r ⊢ (record <_label ↦ ?l>)>) (doc \"d\") 1) (document g (:a 1))")
    , ("an earlier argument named as a value, refused, is the one error", failsWithout "is a value written"
                                                                          (later <> "(document g (:a (later \"x\" 5)))"))

      -- A failure shows the type as it was checked, its values put in place, and the value given
    , ("a result's type with its values",         failsWith "expectedRefinement = \"Gt 3\""
                                                            "(define/procedure above ⊢ (gt n) (<n ⊢ number>) (doc \"d\") (- n 1)) (document g (:a (above 3)))")
    , ("the value given, as itself",              failsWith "givenValue = Just \"5\""
                                                            (later <> "(document g (:a (later 9 5)))"))
    , ("and beside what more is known of it",     failsWith "givenValue = Just \"\\\"Spring\\\", a text without a URI scheme\""
                                                            "(document g (:a <\"Spring\" ⊢ uri>))")
    , ("a record by its sketch alone",            failsWith "givenValue = Nothing"
                                                            "(document g (:a <(make record :a 1) ⊢ number>))")
    ]
    where
    later   = "(define/procedure later ⊢ number (<n ⊢ number> <m ⊢ (gt n)>) (doc \"d\") m) "
    each    = "(define/procedure each ⊢ (array p) (<p ⊢ refinement> <xs ⊢ (array p)>) (doc \"d\") xs) "
    ordered = "(define/refinement r <x ⊢ data> (<n ⊢ number> <m ⊢ (gt n)>) (doc \"d\")) "
    same    = "(define/procedure same ⊢ number (<n ⊢ number> <m ⊢ n>) (doc \"d\") m) "
    labelled = "(define/procedure f ⊢ number (<r ⊢ (record <_label ↦ ?l>)> <s ⊢ (size l)>) (doc \"d\") 1) "
    vector ="(define/refinement vector <xs ⊢ (∩ (array p) (size n))> (<p ⊢ refinement> <n ⊢ number>) (doc \"A sequence of n elements, each in p.\")) "
    inIt   = "(define/refinement in-it <x ⊢ data> (<p ⊢ refinement>) (doc \"d\") <x ∈ p>) "
    small  = "(define/refinement small <n ⊢ (lt 3)> (doc \"Below 3.\")) "
    russell = "(define/refinement russell <r ⊢ refinement> (doc \"The refinements not in themselves.\") (not <r ∈ r>)) "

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
    [ ("a value with it passes on",               compilesToJSON (titled <> "(document g (:r #titled (:_label \"A\")))")
                                                                 "{\"r\": {\"_label\": \"A\"}}")
    , ("a value without it fails",                failsWith "expectedRefinement = \"Titled\", actualRefinement = \"a record\""
                                                            (titled <> "(document g (:r #titled (:x 1)))"))
    , ("at the value",                            failsWith "line 1, col 79"
                                                            (titled <> "(document g (:r #titled (:x 1)))"))
    , ("with its doc as the rule it broke",       failsWith "Titled: Has a label."
                                                            "(define/refinement titled (#record r) (doc \"Has a label.\") (has r _label)) (document g (:r #titled (:x 1)))")
    , ("or saying it has none",                   failsWith "Titled has no doc, so the rule it asserts cannot be shown."
                                                            (titled <> "(document g (:r #titled (:x 1)))"))
    , ("an error inside it stays that error",     failsWith "expectedRefinement = \"Record\", actualRefinement = \"Text\""
                                                            (titled <> "(document g (:r #titled \"a\"))"))
    , ("outside its domain, at the value",         failsWith "line 1, col 79"
                                                            (titled <> "(document g (:r #titled \"a\"))"))

      -- Wherever a built-in property is written
    , ("satisfies asks it",                       compilesToJSON (titled <> "(document g (:a (satisfies (:_label \"A\") #titled) :b (satisfies (:x 1) #titled)))")
                                                                 "{\"a\": true, \"b\": false}")
    , ("as a case branch's head",                 compilesToJSON (titled <> "(document g (:r (case (:x 1) ((satisfies #titled) \"titled\") (otherwise \"untitled\"))))")
                                                                 "{\"r\": \"untitled\"}")
    , ("satisfies answers false outside its domain", compilesToJSON (titled <> "(document g (:r (satisfies \"a\" #titled)))")
                                                                 "{\"r\": false}")
    , ("a parameter's contract",                 compilesToJSON (titled <> "(define/procedure name-of (#titled r) (get r _label)) (document g (:r (name-of (:_label \"A\"))))")
                                                                 "{\"r\": \"A\"}")
    , ("which an argument without it fails",      failsWith "line 1, col 134"
                                                            (titled <> "(define/procedure name-of (#titled r) (get r _label)) (document g (:r (name-of (:x 1))))"))
    , ("a return type",                           failsWith "line 1, col 89"
                                                            (titled <> "(define/procedure mint #titled () (:x 1)) (document g (:r mint))"))

      -- Every tag is resolved as written, before anything is evaluated
    , ("an unknown one is reported at the tag",   failsWith "line 1, col 71"
                                                            (titled <> "(document g (:r #titeld (:_label \"A\")))"))
    , ("with the nearest property",               failsWith "Perhaps you meant: 'Titled'?"
                                                            (titled <> "(document g (:r #titeld (:_label \"A\")))"))
    , ("or built-in name",                        failsWith "Perhaps you meant: 'Date'?"
                                                            "(document g (:r #str \"a\"))")
    , ("every built-in name in the tree",         failsWith "Perhaps you meant: 'Duration'?"
                                                            "(document g (:r <\"P1D\" ⊢ duraton>))")
    , ("in a function no graph calls",            failsWith "Unknown refinement: Titeld"
                                                            (titled <> "(define/procedure unused (r) #titeld r) (document g (:r 1))"))
    , ("and in a parameter's contract",           failsWith "Unknown refinement: Titeld"
                                                            "(define/procedure f (#titeld r) r) (document g (:r 1))")
    , ("a function is not a refinement",          failsWith "'F' is a function, not a refinement, so it cannot be asserted."
                                                            "(define/procedure f (x) x) (document g (:r #f 1))")

      -- A tag is a call of its property, so recursion through it must go down
    , ("asserting itself on a part goes down",    compilesToJSON "(define/refinement labelled (#record r) (and (has r _label) (forall (get-or r () part) (fn (#record p) (satisfies p #labelled))))) (document g (:a <(:_label \"A\" :part ((:_label \"B\"))) ∈ labelled> :b <(:_label \"A\" :part ((:x 1))) ∈ labelled>))"
                                                                 "{\"a\": true, \"b\": false}")
    , ("on the whole value it is recursion",      failsWith "'p' calls itself"
                                                            "(define/refinement p (#record r) (satisfies r #p)) (document g (:r (p (:a 1))))")
    , ("as is being its own contract",            failsWith "'p' calls itself"
                                                            "(define/refinement p (#p x) true) (document g (:r (p 1)))")
    ]
    where
    titled = "(define/refinement titled (#record r) (has r _label)) "
