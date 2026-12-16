module Ouro.LetTest
( letAndFn
) where

import           Hedgehog
import           MLUtils  (compilesToJSON, compilesWithoutWarnings, failsWith,
                           warnsWith)
import qualified Utils    as Lisp


-- 'let' and 'fn' replaced 'define' and a local 'defun', and 'defun' became 'defn'; 'define'
-- and 'defun' are now ordinary names:
--
--   (fn (x y) expr)              an anonymous function value
--   (let ($name expr ...) expr)  private bindings, then one result expression. The
--                                bindings can refer to each other in any order (Scheme's
--                                letrec); a cycle is an error. '$' marks a binding that is
--                                never output, as ':' marks a key that is.
--   (define/procedure name (x) expr)         a top-level function (was defun)
--   (document name expr)            a graph is one expression, usually a Record
--
-- Every body (function, graph, let) is then exactly one expression. These tests compare
-- against JSON rather than another program, so they keep their meaning while the syntax
-- around them changes.
letAndFn :: Group
letAndFn = Group "Bindings: let, fn and defn"
    [ ("a graph is one expression",                compilesToJSON "let g : Document =\n  a = 1\n"
                                                                  "{\"a\": 1}")
    , ("let binds values for one expression",      compilesToJSON "let g : Document =\n  r = a + b\n      where a = 1\n            b = a + 1\n"
                                                                  "{\"r\": 3}")
    , ("let bindings can be in any order",         compilesToJSON "let g : Document =\n  r = b\n      where b = a + 1\n            a = 1\n"
                                                                  "{\"r\": 2}")
    , ("let keeps private values out of a Record", compilesToJSON "let g : Document =\n  id = getty + \"300033618\"\n  where getty = \"http://vocab.getty.edu/aat/\"\n"
                                                                  "{\"id\": \"http://vocab.getty.edu/aat/300033618\"}")
    , ("let bindings shadow outer ones",           compilesToJSON "let g : Document =\n  x = \"outer\"\n  r = x\n      where x = \"inner\"\n"
                                                                  "{\"x\": \"outer\", \"r\": \"inner\"}")
    , ("a fn is a value",                          compilesToJSON "let g : Document =\n  r = inc 41\n      where inc = fn n => n + 1\n"
                                                                  "{\"r\": 42}")
    , ("a fn closes over its let",                 compilesToJSON "let g : Document =\n  r = add 5\n      where base = 10\n            add  = fn n => base + n\n"
                                                                  "{\"r\": 15}")
    , ("a fn can be passed to a function",         compilesToJSON "let apply_to f x = f x\nlet g : Document =\n  r = apply_to (fn n => n * 2) 21\n"
                                                                  "{\"r\": 42}")
    , ("a function body can use let",              compilesToJSON "let person who =\n  type   = t\n  _label = who\n  where t = \"Person\"\nlet g : Document =\n  p = person \"Manet\"\n"
                                                                  "{\"p\": {\"type\": \"Person\", \"_label\": \"Manet\"}}")
    , ("a let in a function sees its parameters",  compilesToJSON "let label_of who =\n  _label = full\n  where full = who + \" (painter)\"\nlet g : Document =\n  p = label_of \"Manet\"\n"
                                                                  "{\"p\": {\"_label\": \"Manet (painter)\"}}")
    , ("a fn body can use let",                    compilesToJSON "let g : Document =\n  r = twice 21\n      where twice = fn n => (m where m = n * 2)\n"
                                                                  "{\"r\": 42}")
    , ("a let can be an attribute value in a function's record", compilesToJSON "let node id =\n  id   = id\n  part =\n    id = sub\n    where sub = id + \"/1\"\nlet g : Document =\n  r = node \"x\"\n"
                                                                  "{\"r\": {\"id\": \"x\", \"part\": {\"id\": \"x/1\"}}}")
    , ("a returned fn keeps its function's let",   compilesToJSON "let adder base =\n  add\n  where add = fn n => base + n\nlet g : Document =\n  r = add10 5\n      where add10 = adder 10\n"
                                                                  "{\"r\": 15}")
      -- The Lisp's own syntax, going with it
    , ("a function body is one let, not several",  Lisp.failsWith "more than one result expression"
                                                             "(define/procedure f (x) (let ($a 1) a) (let ($b 2) b)) (document g (:r (f 1)))")

    -- A result is written as it would be anywhere else, so one value in parentheses is
    -- an array of that value. It compiles, with a warning. The Lisp's, going with it: ML writes
    -- an array in brackets, [ "hello" ], never by parentheses
    , ("a parenthesised result is an array",       Lisp.compilesToJSON "(define/procedure f () (\"hello\")) (document g (:r (f)))"
                                                                  "{\"r\": [\"hello\"]}")
    , ("a defn result in parentheses warns",       Lisp.warnsWith "The result of 'f' is an array of one value"
                                                             "(define/procedure f () (\"hello\")) (document g (:r (f)))")
    , ("a fn result in parentheses warns",         Lisp.warnsWith "Perhaps remove the parentheses: 1"
                                                             "(document g (let ($f (fn () (1))) (:r (f))))")
    , ("a bare result does not warn",              Lisp.compilesWithoutWarnings "(define/constant f \"hello\") (document g (:r (let ($h (fn () true)) (h)) :s (f)))")
    , ("a record or call result does not warn",    Lisp.compilesWithoutWarnings "(define/constant one 1) (define/constant f (:a (one))) (document g (:r (f) :s ((one))))")
    , ("an array of several values does not warn", Lisp.compilesWithoutWarnings "(define/constant f (1 2)) (document g (:r (f)))")
    , ("a parenthesised attribute value does not warn", Lisp.compilesWithoutWarnings "(document g (:r (\"hello\")))")

    -- Errors, checked by message
    , ("a cycle in let is an error",               failsWith "references itself"
                                                             "let g : Document =\n  r = a\n      where a = b\n            b = a\n")
      -- The Lisp's own syntax, going with it
    , ("a let body is one expression",             Lisp.failsWith "exactly one"
                                                             "(document g (:r (let ($a 1) a a)))")
      -- The Lisp's own syntax, going with it
    , ("a spliced graph is an error",              Lisp.failsWith "one expression"
                                                             "(document g :a 1)")
    , ("define on its own is no name",             Lisp.failsWith "'define' is not a definition"
                                                             "(document g (:a 1 :b (define :c 2)))")
    , ("so no function is named define",           Lisp.failsWith "'define' is not a definition"
                                                             "(define/procedure define (x) x) (document g (:r (define 1)))")
    , ("a name may start with defn",               compilesToJSON "let defnode defnx = defnx\nlet g : Document =\n  r = defnode 1\n"
                                                                  "{\"r\": 1}")
    , ("a name may start with null",               compilesToJSON "let null_result x = x\nlet g : Document =\n  r = null_result 1\n"
                                                                  "{\"r\": 1}")
    , ("or with true or false",                    compilesToJSON "let truer x = x\nlet falsey x = x\nlet g : Document =\n  r = truer (falsey 1)\n"
                                                                  "{\"r\": 1}")
    , ("a graph may start with null",              compilesToJSON "let null_results : Document =\n  r = 2\nlet g : Document =\n  r = 1\n"
                                                                  "{\"r\": 1}")
    , ("and so may a binding, read where it is used", compilesToJSON "let g : Document =\n  null-ish = null_ish\n  r        = null_ish\n  where null_ish = 1\n"
                                                                  "{\"null-ish\": 1, \"r\": 1}")
    , ("a literal still ends at a delimiter or a comment", compilesToJSON "let g : Document =\n  a = [ true | false ]\n  b = true\n"
                                                                  "{\"a\": [true, false], \"b\": true}")
      -- The Lisp's own syntax, going with it
    , ("defun is an ordinary name",                Lisp.failsWith "'defun' cannot begin a form at the top level"
                                                             "(defun f () 1) (document g (:r (f)))")
    , ("a local defun is a call",                  Lisp.failsWith "'defun' is not bound here"
                                                             "(define/procedure outer () (defun inner () 1)) (document g (:r (outer)))")
    , ("a function may be named defun",            compilesToJSON "let defun x = x\nlet g : Document =\n  r = defun 1\n"
                                                                  "{\"r\": 1}")
      -- The Lisp's own syntax, going with it
    , ("a local defn is replaced by fn",           Lisp.failsWith "(fn "
                                                             "(define/procedure outer () (define/procedure inner () 1) (inner)) (document g (:r (outer)))")

    , ("a where binding can hold a record",        compilesToJSON "let g : Document =\n  r = node\n  where node = (type = \"Type\"; _label = \"Painting\")\n"
                                                                  "{\"r\": {\"type\": \"Type\", \"_label\": \"Painting\"}}")
    , ("array puts a bound record in an array",    compilesToJSON "let g : Document =\n  r = [ m ]\n  where m = (id = \"manet\")\n"
                                                                  "{\"r\": [{\"id\": \"manet\"}]}")

    -- The Lisp's let, going with it: '$' marks a private binding, ':' a key in the output
    , ("a $ name can be any symbol",               Lisp.compilesToJSON "(document g (let ($ok? true $count+1 2) (:r ok? :s count+1)))"
                                                                  "{\"r\": true, \"s\": 2}")
    , ("a key in a let is an error",               Lisp.failsWith "marks a key in the output"
                                                             "(document g (:r (let (:a 1) a)))")
    , ("a let binds only $ pairs",                 Lisp.failsWith "A let binds private values"
                                                             "(document g (let (1 2) 3))")
    , ("a $ binding in a record is an error",      Lisp.failsWith "is a private binding"
                                                             "(document g (:a 1 $b 2))")
    , ("a $ binding as a graph is an error",       Lisp.failsWith "is a private binding"
                                                             "(document g ($b 2))")
    , ("a $ binding in an array is an error",      Lisp.failsWith "is a private binding"
                                                             "(document g (:r (1 $b 2)))")
    , ("a $ binding as a value is an error",       Lisp.failsWith "is a private binding"
                                                             "(document g (:r $b 2))")

    -- '$' only defines: a reference is the bare name, and a stray '$name' never takes
    -- the expression after it
    , ("$name in a call is reported, not paired",  Lisp.failsWith "write its name without '$': base"
                                                             "(document g (let ($base \"https://a.org/\") (:r (+ $base \"x\"))))")
    , ("$name before a closing parenthesis",       Lisp.failsWith "write its name without '$': base"
                                                             "(define/procedure f (x) x) (document g (let ($base 1) (:r (f $base))))")
    , ("$name as an attribute value",              Lisp.failsWith "write its name without '$': base"
                                                             "(document g (let ($base 1) (:r $base)))")
    , ("a $ name needs a value",                   Lisp.failsWith "has no value"
                                                             "(document g (let ($a 1 $b) a))")
    , ("a binding's value can desugar",            compilesToJSON "let g : Document =\n  r = end\n  where end = (\"2020-01-01T00:00:00Z\" :: Date) + thru (days 1)\n"
                                                                  "{\"r\": \"2020-01-02T23:59:59Z\"}")
    , ("a binding's value can be typed",           compilesToJSON "let g : Document =\n  r = base\n  where base = \"https://a.org/b\" :: Uri\n"
                                                                  "{\"r\": \"https://a.org/b\"}")

    -- A binding never sees itself: inside its own expression, its name refers outward
    , ("an attribute pair outputs the binding of its name", compilesToJSON "let g : Document =\n  label = label\n  where label = \"Spring\"\n"
                                                                  "{\"label\": \"Spring\"}")
    , ("a template outputs its parameters by name", compilesToJSON "let node id type =\n  id   = id\n  type = type\nlet g : Document =\n  r = node \"1\" \"Type\"\n"
                                                                  "{\"r\": {\"id\": \"1\", \"type\": \"Type\"}}")
    , ("a nested attribute pair never sees the outer one", failsWith "is a key of a record around it"
                                                             "let g : Document =\n  label = \"outer\"\n  inner =\n    label = label\n")
    , ("a let binding sees the outer one",         compilesToJSON "let g : Document =\n  r = x\n      where x = x + 1\n  where x = 1\n"
                                                                  "{\"r\": 2}")
    , ("with nothing outside, the name is unbound", failsWith "ScopeError"
                                                             "let g : Document =\n  a = a\n")
    , ("siblings never see each other",            failsWith "is a key of a record around it"
                                                             "let g : Document =\n  a = b\n  b = 1\n")
    , ("let bindings in a cycle are an error",     failsWith "references itself"
                                                             "let g : Document =\n  a = a\n  where a = b\n        b = a\n")
    , ("an argument is the caller's binding",      compilesToJSON "let f x =\n  x = x\nlet g : Document =\n  r = f x\n  where x = \"caller\"\n"
                                                                  "{\"r\": {\"x\": \"caller\"}}")
    ]
