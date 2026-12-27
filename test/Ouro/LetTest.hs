module Ouro.LetTest
( letAndFn
) where

import           Hedgehog
import           Utils    (compilesToJSON, failsWith)


-- Bindings:
--
--   fn x y => expr            an anonymous function value
--   expr where name = expr …  private bindings over one expression. They can refer to each
--                             other in any order (Scheme's letrec); a cycle is an error. A
--                             binding is never output, as a key is.
--   let name x = expr         a top-level function
--   let name : Document = …   a document, one expression, usually a record
--
-- Every body (function, document, where) is exactly one expression. These tests compare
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
    , ("let keeps private values out of a Record", compilesToJSON "let g : Document =\n  id = getty ++ \"300033618\"\n  where getty = \"http://vocab.getty.edu/aat/\"\n"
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
    , ("a let in a function sees its parameters",  compilesToJSON "let label_of who =\n  _label = full\n  where full = who ++ \" (painter)\"\nlet g : Document =\n  p = label_of \"Manet\"\n"
                                                                  "{\"p\": {\"_label\": \"Manet (painter)\"}}")
    , ("a fn body can use let",                    compilesToJSON "let g : Document =\n  r = twice 21\n      where twice = fn n => (m where m = n * 2)\n"
                                                                  "{\"r\": 42}")
    , ("a let can be an attribute value in a function's record", compilesToJSON "let node id =\n  id   = id\n  part =\n    id = sub\n    where sub = id ++ \"/1\"\nlet g : Document =\n  r = node \"x\"\n"
                                                                  "{\"r\": {\"id\": \"x\", \"part\": {\"id\": \"x/1\"}}}")
    , ("a returned fn keeps its function's let",   compilesToJSON "let adder base =\n  add\n  where add = fn n => base + n\nlet g : Document =\n  r = add10 5\n      where add10 = adder 10\n"
                                                                  "{\"r\": 15}")

    -- Errors, checked by message
    , ("a function body has one result",           failsWith "has more than one result expression"
                                                             "let f x =\n  1\n  2\nlet g : Document =\n  r = f 1\n")
    , ("a cycle in let is an error",               failsWith "references itself"
                                                             "let g : Document =\n  r = a\n      where a = b\n            b = a\n")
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
    , ("a function may be named defun",            compilesToJSON "let defun x = x\nlet g : Document =\n  r = defun 1\n"
                                                                  "{\"r\": 1}")
    , ("a where binding can hold a record",        compilesToJSON "let g : Document =\n  r = node\n  where node = (type = \"Type\"; _label = \"Painting\")\n"
                                                                  "{\"r\": {\"type\": \"Type\", \"_label\": \"Painting\"}}")
    , ("array puts a bound record in an array",    compilesToJSON "let g : Document =\n  r = [ m ]\n  where m = (id = \"manet\")\n"
                                                                  "{\"r\": [{\"id\": \"manet\"}]}")
    , ("a binding needs a value",                  failsWith "This = has no value after it"
                                                             "let g : Document =\n  r = a\n  where a =\n")
    , ("a binding's value can desugar",            compilesToJSON "let g : Document =\n  r = ok\n  where ok = 1 < 2 and 2 < 3\n"
                                                                  "{\"r\": true}")
    , ("a binding's value can be typed",           compilesToJSON "let g : Document =\n  r = base\n  where base = \"https://a.org/b\" :: Uri\n"
                                                                  "{\"r\": \"https://a.org/b\"}")

    -- A binding never sees itself: inside its own expression, its name refers outward
    , ("an attribute pair outputs the binding of its name", compilesToJSON "let g : Document =\n  label = label\n  where label = \"Spring\"\n"
                                                                  "{\"label\": \"Spring\"}")
    , ("a template outputs its parameters by name", compilesToJSON "let node id type =\n  id   = id\n  type = type\nlet g : Document =\n  r = node \"1\" \"Type\"\n"
                                                                  "{\"r\": {\"id\": \"1\", \"type\": \"Type\"}}")
    , ("a nested attribute pair never sees the outer one", failsWith "is a key of a record around it"
                                                             "let g : Document =\n  label = \"outer\"\n  inner =\n    label = label\n")
    , ("a let binding sees the outer one",         compilesToJSON "let g : Document =\n  r = y\n      where y = x + 1\n  where x = 1\n"
                                                                  "{\"r\": 2}")
    , ("but may not rebind its name",              failsWith "is bound by the where around it too"
                                                             "let g : Document =\n  r = x\n      where x = x + 1\n  where x = 1\n")
    , ("with nothing outside, the name is unbound", failsWith "ScopeError"
                                                             "let g : Document =\n  a = a\n")
    , ("siblings never see each other",            failsWith "is a key of a record around it"
                                                             "let g : Document =\n  a = b\n  b = 1\n")
    , ("let bindings in a cycle are an error",     failsWith "references itself"
                                                             "let g : Document =\n  a = a\n  where a = b\n        b = a\n")
    , ("an argument is the caller's binding",      compilesToJSON "let f x =\n  x = x\nlet g : Document =\n  r = f x\n  where x = \"caller\"\n"
                                                                  "{\"r\": {\"x\": \"caller\"}}")
    ]
