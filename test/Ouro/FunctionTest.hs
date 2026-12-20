{-# LANGUAGE GADTs #-}

module Ouro.FunctionTest
( documentation
, expressionBodies
, mapping
, lambdas
, plainNames
, signatures
, threading
, adjoining
, constants
, properties
, assertions
) where

import qualified Data.Map.Strict             as Map
import qualified Data.Ouro.Lisp.Module.Types as M
import qualified Data.Ouro.ML.Parser         as ML
import qualified Data.Text                   as T
import           Hedgehog
import           Utils                       (compilesLike, compilesToJSON,
                                              compilesWithoutWarnings,
                                              failsWith, failsWithout, warnsWith)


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
    , ("a where around a record",                 compilesLike "let node x =\n  value = next\n  where next = x + 1\nlet g : Document =\n  r = node 1\n"
                                                               "let g : Document =\n  r = (value = 2)\n")
    , ("a let around a primitive",               compilesLike "let twice_next x =\n  next * 2\n  where next = x + 1\nlet g : Document =\n  r = twice_next 1\n"
                                                               "let g : Document =\n  r = 4\n")
    , ("a where-bound fn in the body",            compilesLike "let outer x =\n  inner x\n  where inner = fn n => n + 6\nlet g : Document =\n  r = outer 1\n"
                                                               "let g : Document =\n  r = 7\n")
    ]


-- Function names are plain symbols, sharing one namespace with values: whichever
-- binding is innermost wins. A trailing '!' is still allowed, but no longer required.
plainNames :: Group
plainNames = Group "Functions: names are plain symbols, in one namespace"
    [ ("a function with a plain name",             compilesLike "let twice x = 2 * x\nlet g : Document =\n  r = twice 2\n"
                                                                "let g : Document =\n  r = 4\n")
    , ("a constant with a plain name",             compilesLike "let getty = \"http://vocab.getty.edu/aat/\"\nlet g : Document =\n  u = getty\n"
                                                                "let g : Document =\n  u = \"http://vocab.getty.edu/aat/\"\n")
    , ("a local function with a plain name",       compilesLike "let outer x =\n  inner x\n  where inner = fn n => n * 7\nlet g : Document =\n  r = outer 1\n"
                                                                "let g : Document =\n  r = 7\n")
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
    , ("calling a value that shadows a function",  failsWith "not a function"
                                                             "let label x = x\nlet g : Document =\n  r = label 1\n  where label = \"value\"\n")

      -- A define/procedure may take a built-in's name, and replaces it everywhere, with a warning
    , ("a defn named after a built-in warns",      warnsWith "The procedure 'eq' replaces ouro/prelude's 'eq'"
                                                             "let eq a b = true\nlet g : Document =\n  r = 1 == 2\n")
    , ("it replaces calls",                        compilesToJSON "let eq a b = true\nlet g : Document =\n  r = 1 == 2\n"
                                                                  "{\"r\": true}")
      -- A comparison heading a branch asks it, as a relation, which a procedure is not
    , ("and a branch asking it is refused",        failsWith "'Eq' is a function, not a refinement"
                                                              "let eq a b = true\nlet g : Document =\n  s = 1\n        | Eq 2 = \"guard\"\n        | otherwise = \"no\"\n")
    , ("other names do not warn",                  compilesWithoutWarnings "let mine a b = true\nlet g : Document =\n  r = mine 1 2\n")

      -- Functions and graphs are named in kebab-case, with a warning otherwise
    , ("a camelCase defn warns",                   warnsWith "Perhaps rename it 'make-place'"
                                                             "let makePlace = 1\nlet g : Document =\n  r = makePlace\n")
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
    , ("a typed fn",                              compilesToJSON "let g : Document =\n  r = double 21\n  where double = fn (n : Number) => n * 2\n"
                                                                 "{\"r\": 42}")
    , ("an untyped parameter beside a typed one", compilesToJSON "let pair (a : Number) b = [ a | b ]\nlet g : Document =\n  r = pair 1 \"two\"\n"
                                                                 "{\"r\": [1, \"two\"]}")
    , ("a typed parameter converts to a date",    compilesToJSON "let year_end (d : Date) : Date = shift/forward_through d (years 1)\nlet g : Document =\n  r = year_end \"2020-01-01T00:00:00Z\"\n"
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
    , ("an unused argument is still checked",     failsWith "expectedRefinement = \"Number\""
                                                            "let second (a : Number) b = b\nlet g : Document =\n  r = second \"x\" 2\n")
    , ("a result of the wrong type",              failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "let label who : Number = who + \"!\"\nlet g : Document =\n  r = label \"a\"\n")
    , ("it is reported at the body",              failsWith "line 1, col 30"
                                                            "let label who : Number = who ++ \"!\"\nlet g : Document =\n  r = label \"a\"\n")
    , ("a value that is not a function",          failsWith "expectedRefinement = \"Function\""
                                                            "let apply (f : Function) x = f x\nlet g : Document =\n  r = apply 1 2\n")

      -- A binder, <n ⊢ number>, types a parameter, and ⊢ after the name the result: the same
      -- signatures, the requirement a refinement's name
    , ("a binder types a parameter",              compilesToJSON "let node (id : Uri) type : Record =\n  id   = id\n  type = type\nlet g : Document =\n  r = node \"https://a.org/x\" \"Type\"\n"
                                                                 "{\"r\": {\"id\": \"https://a.org/x\", \"type\": \"Type\"}}")
    , ("and converts as a tag does",              compilesToJSON "let year_end (d : Date) : Date = shift/forward_through d (years 1)\nlet g : Document =\n  r = year_end \"2020-01-01T00:00:00Z\"\n"
                                                                 "{\"r\": \"2021-12-31T23:59:59Z\"}")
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
    , ("a value is a return type, its singleton", failsWith "role = ResultOf (Defined \"f\")"
                                                            "let f n : 1 = n\nlet g : Document =\n  a = f 1\n  b = f 2\n")

      -- A parameter takes at least one element by its type, as a null result needs a source
    , ("so a parameter can take at least one element", failsWith "expectedRefinement = \"Size (Gt 0)\""
                                                            "let sources (s : Text) (xs : Array ∩ Size (Gt 0)) = s\nlet g : Document =\n  r = sources \"a\" [ ]\n")
    , ("a name is bound once",                    failsWith "bound more than once"
                                                            "let f a a = a\nlet g : Document =\n  r = f 1 2\n")
    ]


-- fn makes a function as a value: its parameters in order, each one argument, closing over the
-- scope it is written in. The Lisp's holes, a call with ? among its arguments, went with it.
lambdas :: Group
lambdas = Group "Functions: fn, a function given as a value"
    [ ("parameters follow their order",           compilesToJSON "let g : Document =\n  r = f 1 10\n  where f = fn a b => [ a | b | a ]\n"
                                                                 "{\"r\": [1, 10, 1]}")
    , ("a fn closes over its scope",              compilesToJSON "let adder n = fn m => m + n\nlet g : Document =\n  r = add10 5\n  where add10 = adder 10\n"
                                                                 "{\"r\": 15}")
    , ("it takes one argument per parameter",     failsWith "IncorrectArity"
                                                            "let g : Document =\n  r = inc 1 2\n  where inc = fn n => n + 1\n")
    ]


-- (map f array) calls f on each element of an Array. Each call is an ordinary call, so
-- arity, signatures and the recursion check apply as they do anywhere else.
mapping :: Group
mapping = Group "Functions: map calls a function on each element"
    [ ("map with a defn",                         compilesToJSON "let label who =\n  _label = who\nlet g : Document =\n  r = map [ \"Manet\" | \"Proust\" ] label\n"
                                                                 "{\"r\": [{\"_label\": \"Manet\"}, {\"_label\": \"Proust\"}]}")
    , ("map with a fn over records",              compilesToJSON "let g : Document =\n  r = map [ (id = 1) | (id = 2) ] (fn (r : Record id -> ?i ..) => i)\n"
                                                                 "{\"r\": [1, 2]}")
    , ("map with a built-in",                     compilesToJSON "let g : Document =\n  r = map [ 1 | 2 ] years\n"
                                                                 "{\"r\": [\"P1Y\", \"P2Y\"]}")
    , ("map over an empty array",                 compilesToJSON "let g : Document =\n  r = map [ ] (fn n => n + 1)\n  s = map (empty :: Array) (fn n => n + 1)\n"
                                                                 "{\"r\": [], \"s\": []}")
    , ("map is only reserved as a function name", compilesToJSON "let g : Document =\n  map = map\n  r   = map\n  where map = 5\n"
                                                                 "{\"map\": 5, \"r\": 5}")

    -- Each element is checked by the function's signature, and reported at the Array
    , ("a typed parameter checks each element",   failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "let double (n : Number) = n * 2\nlet g : Document =\n  r = map [ 1 | \"x\" | 3 ] double\n")
    , ("it is reported at the array",             failsWith "line 3, col 11"
                                                            "let double (n : Number) = n * 2\nlet g : Document =\n  r = map [ 1 | \"x\" | 3 ] double\n")
    , ("a result is checked by the return type",  failsWith "expectedRefinement = \"Number\""
                                                            "let shout n : Number = n ++ \"!\"\nlet g : Document =\n  r = map [ \"a\" ] shout\n")

    -- Errors
    , ("the function takes one argument",         failsWith "IncorrectArity"
                                                            "let g : Document =\n  r = map [ 1 | 2 ] (fn a b => a)\n")
    , ("map needs a function",                    failsWith "a function to map with"
                                                            "let g : Document =\n  r = map [ 1 | 2 ] 1\n")
    , ("map needs an array",                      failsWith "an Array to map over"
                                                            "let g : Document =\n  r = map 5 (fn n => n + 1)\n")
    , ("a record is not an array",                failsWith "an Array to map over"
                                                            "let g : Document =\n  r = map (a = 1) (fn n => n + 1)\n")
    , ("map takes an array and a function",       failsWith "map is written map xs f"
                                                            "let g : Document =\n  r = map (fn n => n + 1)\n")
    , ("map can name a function, which shadows it", compilesToJSON "let map x = x\nlet g : Document =\n  r = map 1\n"
                                                            "{\"r\": 1}")
    , ("a function maps itself until an element is no Array", failsWith "an Array to map over"
                                                            "let f x = map x f\nlet g : Document =\n  r = f [ 1 ]\n")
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
    , ("with adds a context as any pair, last",   compilesToJSON (base <> "let g : Document =\n  r =\n    include base\n    @context = \"https://a.org/c.json\"\n")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"T\", \"@context\": \"https://a.org/c.json\"}}")

    -- Each step receives the value as its first argument, or where a hole marks it
    , ("-> threads with",                         compilesToJSON (base <> "let g : Document =\n  r =\n    include base\n    type   = \"Mine\"\n    _label = \"L\"\n")
                                                                 "{\"r\": {\"id\": \"1\", \"type\": \"Mine\", \"_label\": \"L\"}}")
    , ("a bare name is called with the value",    compilesToJSON "let wrap r = [ r ]\nlet g : Document =\n  r = 1 |> wrap\n"
                                                                 "{\"r\": [1]}")
    , ("a fn step is called with the value",      compilesToJSON "let g : Document =\n  r = 1 |> (fn x => x + 1)\n"
                                                                 "{\"r\": 2}")
    , ("pipelines nest",                          compilesToJSON "let g : Document =\n  r = 1 |> (+) 1 |> ( * ) 10\n"
                                                                 "{\"r\": 20}")
    , ("a pipeline of no steps is its value",     compilesToJSON "let g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("a pipeline builds a Linked Art record",   compilesToJSON ( "import linked_art\n"
                                                                <> "let core (id : Uri) type label =\n  id     = id\n  type   = type\n  _label = label\n"
                                                                <> "let aat id label = core (\"http://vocab.getty.edu/aat/\" ++ id) \"Type\" label\n"
                                                                <> "let classified r t = r with classified_as = [ t ]\n"
                                                                <> "let named r n = r with identified_by = [ (type = \"Name\"; content = n) ]\n"
                                                                <> "let g : Document =\n"
                                                                <> "  core \"https://linked.art/example/place/amsterdam/1\" \"Place\" \"Amsterdam\"\n"
                                                                <> "  |> classified (aat \"300008389\" \"City\")\n  |> named \"Amsterdam\"\n  |> linked_art/document\n" )
                                                                 ( "{\"@context\": \"https://linked.art/ns/v1/linked-art.json\", \"id\": \"https://linked.art/example/place/amsterdam/1\", \"type\": \"Place\", \"_label\": \"Amsterdam\", "
                                                                <> "\"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300008389\", \"type\": \"Type\", \"_label\": \"City\"}], "
                                                                <> "\"identified_by\": [{\"type\": \"Name\", \"content\": \"Amsterdam\"}]}" ))

    -- Errors
    , ("a step receives one value",               failsWith "IncorrectArity"
                                                            "let g : Document =\n  r = 1 |> (fn a b => a)\n")
    , ("a step that is not a function",           failsWith "a function to call"
                                                            "let g : Document =\n  r = 1 |> (a = 2)\n")
    ]
    where
    base = "let base =\n  id   = \"1\"\n  type = \"T\"\n"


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
    , ("a key keeps its place, a new one is last", compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (a = 1; k = 2; z = 3) (k = 4; new = 5)\n"
                                                                 "{\"r\": {\"a\": 1, \"k\": [2, 4], \"z\": 3, \"new\": [5]}}")
    , ("records are compared by value",           compilesToJSON "import std/record\nlet g : Document =\n  r = record/adjoin (k = [ (id = \"a\") ]) (k = (id = \"a\"); k2 = 1)\n"
                                                                 "{\"r\": {\"k\": [{\"id\": \"a\"}], \"k2\": [1]}}")
    , ("an array adds elements not there",        compilesToJSON "let g : Document =\n  r = adjoin [ 1 | 2 ] 2 3\n"
                                                                 "{\"r\": [1, 2, 3]}")
    , ("an inlay's attribute pairs are adjoined", compilesToJSON "let g : Document =\n  r = adjoin (k = [ 1 ]) (inlay (k = 2; j = 3))\n"
                                                                 "{\"r\": {\"k\": [1, 2], \"j\": [3]}}")
    , ("a context is gathered, as any key's",     compilesToJSON "import std/record\nlet g : Document =\n  record/adjoin (k = 1; @context = \"https://linked.art/ns/v1/linked-art.json\") (k = 2; @context = \"https://e.org/c.json\")\n"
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
    , ("-> threads adjoin with with",             compilesToJSON "import std/record\nlet g : Document =\n  r = (t = \"X\") with _label = \"L\" |> record/adjoin (k = 1) |> record/adjoin (k = 1; k2 = 2)\n"
                                                                 "{\"r\": {\"t\": \"X\", \"_label\": \"L\", \"k\": [1], \"k2\": [2]}}")
    , ("a fn adjoining can be mapped",            compilesToJSON "import std/record\nlet g : Document =\n  r = map [ (k = 1) | (j = 2) ] (fn r => record/adjoin r (k = 9))\n"
                                                                 "{\"r\": [{\"k\": [1, 9]}, {\"j\": 2, \"k\": [9]}]}")
    , ("a pipeline builds a Linked Art record",   compilesToJSON ( "import std/record\n"
                                                                <> "let aat id label = (id = (\"http://vocab.getty.edu/aat/\" ++ id) :: Uri; type = \"Type\"; _label = label)\n"
                                                                <> "let g : Document =\n"
                                                                <> "  (id = \"https://linked.art/example/place/amsterdam/1\" :: Uri; type = \"Place\"; _label = \"Amsterdam\")\n"
                                                                <> "  |> record/adjoin (classified_as = aat \"300008389\" \"City\")\n"
                                                                <> "  |> record/adjoin (classified_as = [ aat \"300008389\" \"City\" | aat \"300008375\" \"Town\" ])\n"
                                                                <> "  |> record/adjoin (identified_by = (type = \"Name\"; content = \"Amsterdam\"))\n" )
                                                                 ( "{\"id\": \"https://linked.art/example/place/amsterdam/1\", \"type\": \"Place\", \"_label\": \"Amsterdam\", "
                                                                <> "\"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300008389\", \"type\": \"Type\", \"_label\": \"City\"}, "
                                                                <> "{\"id\": \"http://vocab.getty.edu/aat/300008375\", \"type\": \"Type\", \"_label\": \"Town\"}], "
                                                                <> "\"identified_by\": [{\"type\": \"Name\", \"content\": \"Amsterdam\"}]}" ))

    -- Errors
    , ("an element cannot be adjoined to a record", failsWith "attribute pairs, written key = value, to adjoin to a Record"
                                                              "let g : Document =\n  r = adjoin (k = 1) 5\n")
    , ("record/adjoin's base is a record",        failsWith "expectedRefinement = \"Data \\8745 Record\", actualRefinement = \"Array\""
                                                            "import std/record\nlet g : Document =\n  r = record/adjoin [ 1 | 2 ] (k = 5)\n")
    , ("and so is what it adds",                  failsWith "expectedRefinement = \"Data \\8745 Record\", actualRefinement = \"Number\""
                                                            "import std/record\nlet g : Document =\n  r = record/adjoin (k = 1) 5\n")
    , ("a function cannot be compared",           failsWith "values adjoin can compare"
                                                            "import std/array\nlet g : Document =\n  r = array/length (adjoin [ (fn x => x) ] 1)\n")
    , ("an error in a value is reported",         failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
                                                            "import std/record\nlet g : Document =\n  r = record/adjoin (k = 1) (k = 1 + \"a\")\n")
    , ("a key is written once, as in a record",   failsWith "The key 'k' is written twice"
                                                            "import std/record\nlet g : Document =\n  r = record/adjoin (k = 1) (k = 2; k = 3)\n")
    , ("record/adjoin takes two records",         failsWith "IncorrectArity"
                                                            "import std/record\nlet g : Document =\n  r = record/adjoin (k = 1)\n")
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
    , ("a constant named again is the same value", compilesToJSON "let c =\n  n = 1\nlet f x =\n  in    = x\n  again = c\nlet g : Document =\n  a = c\n  b = f c\n  d = c\n"
                                                                 "{\"a\": {\"n\": 1}, \"b\": {\"in\": {\"n\": 1}, \"again\": {\"n\": 1}}, \"d\": {\"n\": 1}}")
    , ("define/constant writes one",              compilesToJSON "let c =\n  n = 1\nlet g : Document =\n  a = c\n  b = c\n"
                                                                 "{\"a\": {\"n\": 1}, \"b\": {\"n\": 1}}")
    , ("with a return type and a doc",            compilesToJSON "let c : Text =\n  doc \"A name.\"\n  \"a\"\nlet g : Document =\n  r = c\n"
                                                                 "{\"r\": \"a\"}")
    , ("whose return type is checked",            failsWith "expectedRefinement = \"Text\""
                                                            "let c : Text = 1\nlet g : Document =\n  r = c\n")
    , ("a function of parameters does not warn", compilesWithoutWarnings "let f x = x\nlet g : Document =\n  r = f 1\n")
    , ("a name that begins with define is a name", compilesToJSON "let defined_thing = 3\nlet g : Document =\n  r = defined_thing\n"
                                                                 "{\"r\": 3}")
    , ("one constant from another",               compilesToJSON "let a = 1\nlet b = a + 1\nlet g : Document =\n  r = b\n"
                                                                 "{\"r\": 2}")
    , ("an imported constant",                    compilesToJSON "import linked_art/vocab\nlet g : Document =\n  r = vocab/artwork\n"
                                                                 "{\"r\": {\"id\": \"http://vocab.getty.edu/aat/300133025\", \"type\": \"Type\", \"_label\": \"Artwork\"}}")

      -- It is called as (c) is
    , ("its return type is checked",              failsWith "expectedRefinement = \"Text\""
                                                            "let c : Text = 1\nlet g : Document =\n  r = c\n")
    , ("an error in its body is reported there",  failsWith "expectedRefinement = \"Number\", actualRefinement = \"Text\""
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
    , ("a constant is no Function",               compilesToJSON "let c = 1\nlet g : Document =\n  a = c ∈ Function\n  b = c ∈ Number\n"
                                                                 "{\"a\": false, \"b\": true}")
    , ("passed on, it is its value",              failsWith "is a Record, not a function"
                                                            "let mk = (v = 1)\nlet call make = make 1\nlet g : Document =\n  r = call mk\n")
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
    , ("the doc is kept with the function",       documents "let one =\n  doc \"One.\"\n  1\nlet g : Document =\n  r = one\n" "one" (Just "One."))
    , ("a function without one has none",         documents "let one = 1\nlet g : Document =\n  r = one\n" "one" Nothing)
    , ("two docs are an error",                   failsWith "is documented more than once"
                                                            "let one =\n  doc \"One.\"\n  doc \"Uno.\"\n  1\nlet g : Document =\n  r = one\n")
    ]
    where
    documents src name expected = withTests 1 . property $
        either (const Nothing) docOf (ML.parseModule "t.ouro" src) === Just expected
        where
        docOf m = case Map.lookup name (M._functionRegistry m) of
                      Just (M.SomeFunction (M.Function _ _ _ doc _ _ _)) -> Just doc
                      Nothing                                            -> Nothing


-- (define/refinement name (#contract x) body) is a property: a function of the property kind,
-- about one value given with a contract, never a function, whose result is #boolean
properties :: Group
properties = Group "Properties: define/refinement"
    [ ("it is a function of the refinement kind", withTests 1 . property $
                                                      fmap kindOf (ML.parseModule "t.ouro" "refinement Titled = <r ∈ Record : r ∈ Has _label>\nlet f x = x\n")
                                                      === Right (Just "refinement", Just "procedure"))

      -- Its result is #boolean, never written
    , ("its body must be Boolean",                failsWith "expectedRefinement = \"Boolean\", actualRefinement = \"Number\""
                                                            "refinement P =\n  <n ∈ Number : n>\nlet g : Document =\n  r = 1 ∈ P\n")
    , ("it is reported at the body",              failsWith "line 2, col 17"
                                                            "refinement P =\n  <n ∈ Number : n>\nlet g : Document =\n  r = 1 ∈ P\n")

      -- Otherwise it is a function as any other
    , ("it can ask itself, going down",           compilesToJSON ( "refinement Labelled =\n  doc \"d\"\n"
                                                                <> "  <r ∈ Record : r ∈ Has _label and (r | Record part -> ?ps .. = forall ps (fn p => p ∈ Labelled) | otherwise = true)>\n"
                                                                <> "let g : Document =\n  a = (_label = \"A\"; part = [ (_label = \"B\") ]) ∈ Labelled\n"
                                                                <> "  b = (_label = \"A\"; part = [ (x = 1) ]) ∈ Labelled\n" )
                                                                 "{\"a\": true, \"b\": false}")
    , ("it shares the defn's namespace",          failsWith "defined more than once"
                                                            "let titled x = 1\nrefinement Titled =\n  <r ∈ Record : true>\nlet g : Document =\n  r = 1\n")
    , ("it keeps a doc",                          documented "refinement Titled =\n  doc \"Has a label.\"\n  Has _label\n" "titled" (Just "Has a label."))
    , ("a warning names it a refinement, as when it replaces a built-in",          warnsWith "The refinement 'Max' replaces ouro/prelude's 'Max'"
                                                            "refinement Max =\n  <xs ∈ Array : true>\nlet g : Document =\n  r = 1\n")
    , ("one without a doc is a warning",          warnsWith "The refinement 'Titled' has no doc"
                                                            "refinement Titled = Has _label\nlet g : Document =\n  r = 1\n")
    , ("one with a doc is not",                   compilesWithoutWarnings "refinement Titled =\n  doc \"Has a label.\"\n  Has _label\nlet g : Document =\n  r = 1\n")

      -- Its arguments, written in a list after its subject, are given where it is asked
    , ("a refinement takes arguments",            compilesToJSON "refinement Above (n : Number) =\n  doc \"d\"\n  <x ∈ Number : x > n>\nlet g : Document =\n  a = 3 ∈ Above 1\n  b = 1 ∈ Above 3\n"
                                                                 "{\"a\": true, \"b\": false}")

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
    , ("a refinement subject is asked of itself", compilesWithoutWarnings (russell <> "let g : Document =\n  r = 1\n"))
    , ("so is half a body, the other half a type", compilesWithoutWarnings (small <> "refinement Mixed =\n  doc \"d\"\n  <r ∈ Refinement : r ∈ Small and not (r ∈ R)>\nlet g : Document =\n  r = 1\n"))
    , ("a data subject is its singleton, so in itself", compilesToJSON "refinement R =\n  doc \"d\"\n  <x ∈ Number : x ∈ X>\nlet g : Document =\n  r = 5 ∈ R\n"
                                                                       "{\"r\": true}")
    , ("a refinement given another asks it",      compilesToJSON (small <> "refinement Asks (p : Refinement) =\n  doc \"d\"\n  <r ∈ Refinement : r ∈ P>\nlet g : Document =\n  a = small ∈ Asks Refinement\n  b = small ∈ Asks Small\n")
                                                                 "{\"a\": true, \"b\": false}")
    , ("Russell's refinement holds another",      compilesToJSON (small <> russell <> "let g : Document =\n  a = Small ∈ Russell\n")
                                                                 "{\"a\": true}")
    , ("and is refused asked of itself",          failsWith "a refinement asked of itself"
                                                            (russell <> "let g : Document =\n  a = Russell ∈ Russell\n"))
    , ("called on itself, refused as any call",   failsWith "'Russell' is a refinement, a set of values, and never called."
                                                            (russell <> "let g : Document =\n  a = russell Russell\n"))
    , ("as is one affirming it, though no paradox", failsWith "a refinement asked of itself"
                                                              "refinement Self =\n  doc \"d\"\n  <r ∈ Refinement : r ∈ R>\nlet g : Document =\n  a = self ∈ Self\n")
    , ("which, asked of another, is run",         compilesToJSON (small <> "refinement Self =\n  doc \"d\"\n  <r ∈ Refinement : r ∈ R>\nlet g : Document =\n  a = small ∈ Self\n")
                                                                 "{\"a\": false}")
    , ("a subject's type never names it",         failsWith "The subject 'r' of the refinement 'R' is named in its own signature."
                                                            "refinement R =\n  doc \"d\"\n  <r ∈ Refinement ∖ R : true>\nlet g : Document =\n  r = 1\n")
    , ("nor a data subject's",                    failsWith "The subject 'x' of the refinement 'R' is named in its own signature."
                                                            "refinement R =\n  doc \"d\"\n  <x ∈ Number ∩ X : true>\nlet g : Document =\n  r = 1\n")
    , ("however deep",                            failsWith "is named in its own signature."
                                                            "refinement R =\n  doc \"d\"\n  <r ∈ Record k -> Array R .. : true>\nlet g : Document =\n  r = 1\n")
    , ("nor an argument's type",                  failsWith "is named in its own signature."
                                                            "refinement R (x : R) =\n  doc \"d\"\n  <r ∈ Refinement : true>\nlet g : Document =\n  r = 1\n")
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
    russell = "refinement Russell =\n  doc \"The refinements not in themselves.\"\n  <r ∈ Refinement : not (r ∈ R)>\n"

    kindOf m = ( kind <$> Map.lookup "titled" (M._functionRegistry m)
               , kind <$> Map.lookup "f" (M._functionRegistry m) )
    kind :: M.SomeFunction -> T.Text
    kind = \case
        M.SomeFunction (M.Function M.RefinementKind _ _ _ _ _ _)  -> "refinement"
        M.SomeFunction (M.Function M.ProcedureKind _ _ _ _ _ _) -> "procedure"
    documented src name expected = withTests 1 . property $
        either (const Nothing) docOf (ML.parseModule "t.ouro" src) === Just expected
        where
        docOf m = case Map.lookup name (M._functionRegistry m) of
                      Just (M.SomeFunction (M.Function _ _ _ doc _ _ _)) -> Just doc
                      Nothing                                            -> Nothing


-- #titled x asserts a property: the property is called on the value, which passes on when it
-- answers true. The static analysis resolves every tag before anything is evaluated.
assertions :: Group
assertions = Group "Properties: assertions, #titled x"
    [ ("a value with it passes on",               compilesToJSON (titled <> "let g : Document =\n  r = (_label = \"A\") :: Titled\n")
                                                                 "{\"r\": {\"_label\": \"A\"}}")
    , ("a value without it fails",                failsWith "expectedRefinement = \"Titled\""
                                                            (titled <> "let g : Document =\n  r = (x = 1) :: Titled\n"))
    , ("at the value",                            failsWith "line 4, col 7"
                                                            (titled <> "let g : Document =\n  r = (x = 1) :: Titled\n"))
    , ("with its doc as the rule it broke",       failsWith "Titled: Has a label."
                                                            "refinement Titled =\n  doc \"Has a label.\"\n  <r ∈ Record : r ∈ Has _label>\nlet g : Document =\n  r = (x = 1) :: Titled\n")
    , ("or saying it has none",                   failsWith "Titled has no doc, so the rule it asserts cannot be shown."
                                                            (titled <> "let g : Document =\n  r = (x = 1) :: Titled\n"))
    , ("an error inside it stays that error",     failsWith "expectedRefinement = \"Record\", actualRefinement = \"Text\""
                                                            (titled <> "let g : Document =\n  r = \"a\" :: Titled\n"))
    , ("outside its domain, at the value",         failsWith "line 4, col 7"
                                                            (titled <> "let g : Document =\n  r = \"a\" :: Titled\n"))

      -- Wherever a refinement is written
    , ("∈ asks it",                               compilesToJSON (titled <> "let g : Document =\n  a = (_label = \"A\") ∈ Titled\n  b = (x = 1) ∈ Titled\n")
                                                                 "{\"a\": true, \"b\": false}")
    , ("as a case branch's head",                 compilesToJSON (titled <> "let g : Document =\n  r = (x = 1)\n        | Titled    = \"titled\"\n        | otherwise = \"untitled\"\n")
                                                                 "{\"r\": \"untitled\"}")
    , ("∈ answers false outside its domain",      compilesToJSON (titled <> "let g : Document =\n  r = \"a\" ∈ Titled\n")
                                                                 "{\"r\": false}")
    , ("a parameter's type",                      compilesToJSON (titled <> "let name_of (r : Titled) : Record = r\nlet g : Document =\n  r = name_of (_label = \"A\")\n")
                                                                 "{\"r\": {\"_label\": \"A\"}}")
    , ("which an argument without it fails",      failsWith "line 5, col 15"
                                                            (titled <> "let name_of (r : Titled) : Record = r\nlet g : Document =\n  r = name_of (x = 1)\n"))
    , ("a return type",                           failsWith "line 3, col 21"
                                                            (titled <> "let mint : Titled = (x = 1)\nlet g : Document =\n  r = mint\n"))

      -- Every refinement is resolved as written, before anything is evaluated
    , ("an unknown one is reported at its name",  failsWith "line 4, col 25"
                                                            (titled <> "let g : Document =\n  r = (_label = \"A\") :: Titeld\n"))
    , ("with the nearest refinement",             failsWith "Perhaps you meant: 'Titled'?"
                                                            (titled <> "let g : Document =\n  r = (_label = \"A\") :: Titeld\n"))
    , ("or built-in name",                        failsWith "Perhaps you meant: 'Date'?"
                                                            "let g : Document =\n  r = \"a\" :: Str\n")
    , ("every built-in name in the tree",         failsWith "Perhaps you meant: 'Duration'?"
                                                            "let g : Document =\n  r = \"P1D\" :: Duraton\n")
    , ("in a function no graph calls",            failsWith "Unknown refinement: Titeld"
                                                            (titled <> "let unused r = r :: Titeld\nlet g : Document =\n  r = 1\n"))
    , ("and in a parameter's contract",           failsWith "Unknown refinement: Titeld"
                                                            "let f (r : Titeld) = r\nlet g : Document =\n  r = 1\n")
    , ("a function is not a refinement",          failsWith "'F' is a function, not a refinement, so it cannot be asserted."
                                                            "let f x = x\nlet g : Document =\n  r = 1 :: F\n")

      -- A tag is a call of its property, so recursion through it must go down
    , ("on the whole value it is recursion",      failsWith "'p' calls itself"
                                                            "refinement P =\n  <r ∈ Record : r ∈ P>\nlet g : Document =\n  r = (a = 1) ∈ P\n")
    , ("as is being its own contract",            failsWith "'p' calls itself"
                                                            "refinement P =\n  <x ∈ P : true>\nlet g : Document =\n  r = p 1\n")
    ]
    where
    titled = "refinement Titled =\n  <r ∈ Record : r ∈ Has _label>\n"
