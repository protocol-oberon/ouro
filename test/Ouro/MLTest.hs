{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedStrings #-}
module Ouro.MLTest
( layout
, noGuessing
, operators
, closedRecords
, keysAsData
, typeNames
, printerLayout
, typedLambdas
, computedArguments
) where

import qualified Data.Text as T
import           Hedgehog
import           Utils     (ml, mlCompiles, mlFails, mlWarnsWithout, printed, printsWith, refusedWith, sameML)


-- A key out of its block, by a column or two, as the spike measured: an error in layout's terms
-- where the line belongs to no block, and silent only where moving the last key out of a block
-- leaves a layout that is right, of another meaning
layout :: Group
layout = Group "ML Ouro: a line out of its block"
    [ ("one column too deep, at its line",        refusedWith "line 5, col 14" "at column 14, but the lines of the block above it are at column 13"
                                                              (production "             took_place_at  = 1" "            carried_out_by = 2"))
    , ("between two blocks' columns, at its line", refusedWith "line 5, col 11" "at column 11, but the lines of the block above it are at column 13"
                                                              (production "          took_place_at  = 1" "            carried_out_by = 2"))
    , ("moved out mid-block, a line late",        refusedWith "line 6, col 13" "at column 13, but the lines of the block above it are at column 9"
                                                              (production "        took_place_at  = 1" "            carried_out_by = 2"))
    , ("the last moved out, a sibling, silently", sameML (production "            took_place_at  = 1" "        carried_out_by = 2")
                                                         "let o : Document = wrapped (produced_by = (type = \"Production\"; took_place_at = 1); carried_out_by = 2)")
    ]
    where
    production third fourth = ml [ "let o : Document ="
                                 , "    wrapped"
                                 , "        produced_by ="
                                 , "            type           = \"Production\""
                                 , third
                                 , fourth ]

-- A space is application, everywhere; a run of literals alone is elements; operators group by
-- a partial order. Where a reading is unclear the parser stops, saying where ( ) or | goes.
noGuessing :: Group
noGuessing = Group "ML Ouro: a space is application, and the parser never guesses"
    [ ("a run of literals is elements",           sameML "let xs = [ 1 2 3 4 ]" "let xs = [ 1 | 2 | 3 | 4 ]")
    , ("texts too, beside a bar",                 sameML "let xs (x : Text) = [ \"en\" \"fr\" | x ]" "let xs (x : Text) = [ \"en\" | \"fr\" | x ]")
    , ("a call in an array, no parentheses",      sameML "let xs = [ f 1 2 | g 3 ]" "let xs = [ (f 1 2) | (g 3) ]")
    , ("operators across orders, grouped",        sameML "let b (x : Number) (y : Text) = x + 1 * 2 == 3 and y ++ \"a\" != \"b\""
                                                         "let b (x : Number) (y : Text) = ((x + (1 * 2)) == 3) and ((y ++ \"a\") != \"b\")")
    , ("a literal and a name: stop",              refusedWith "line 1, col 12" "A literal is never applied"
                                                              "let xs = [ 1 x 2 ]")
    , ("a literal applied anywhere: stop",        refusedWith "line 1, col 9" "A literal is never applied"
                                                              "let n = 1 2")
    , ("++ beside +: stop, no order",             refusedWith "line 1, col 27" "++ and + have no order between them"
                                                              "let t (a : Text) = a ++ b + c")
    , ("+ beside ++: stop the other way",         refusedWith "line 1, col 28" "+ and ++ have no order between them"
                                                              "let t (a : Number) = a + b ++ c")
    , ("comparisons do not chain",                refusedWith "line 1, col 28" "< does not chain"
                                                              "let b (x : Number) = 1 < x < 3")

    -- A key may be any word, a keyword among them; a value's name never one
    , ("keywords as keys",                        mlCompiles (ml [ "let out : Document ="
                                                                 , "    where   = \"Amsterdam\""
                                                                 , "    doc     = 1"
                                                                 , "    include = 2" ])
                                                             "{\"where\": \"Amsterdam\", \"doc\": 1, \"include\": 2}")
    , ("a keyword as a key on one line",          mlCompiles (ml [ "let out : Document ="
                                                                 , "    r = (where = 1; with = 2)" ])
                                                             "{\"r\": {\"where\": 1, \"with\": 2}}")

    -- empty, its kind written beside it
    , ("empty, a definition's type its kind",     mlCompiles (ml [ "let r : Record = empty", "let out : Document =", "    a = r" ]) "{\"a\": {}}")
    , ("empty :: Array, the empty array",         mlCompiles (ml [ "let out : Document =", "    r = (xs = empty :: Array)" ]) "{\"r\": {\"xs\": []}}")
    , ("empty :: Record, the empty record",       mlCompiles (ml [ "let out : Document =", "    r = [ empty :: Record ]" ]) "{\"r\": [{}]}")
    , ("empty under a record type, asserted",     mlFails (ml [ "let out : Document =", "    r = empty :: Record a -> Text .." ]) ["a record without a"])
    , ("empty with no type: stop",                refusedWith "line 1, col 9" "empty takes its kind from a type written beside it"
                                                              "let r = empty")
    , ("empty under a refinement: not yet",       refusedWith "line 1, col 15" "A refinement as its type"
                                                              "let r = empty :: Titled")
    ]

-- A record type in ML is closed, exactly its keys, unless it ends in .., at least them; the
-- Lisp's is always open. A closed type refuses a key it does not list, naming it in the trail,
-- and met with one asking such a key holds nothing.
closedRecords :: Group
closedRecords = Group "ML Ouro: a record type closed unless it says .."
    [ ("closed, a record of exactly its keys",    mlCompiles (taking "Record a -> Number" "(a = 1)") "{\"out\": {\"a\": 1}}")
    , ("closed, a key it does not list refused",  mlFails (taking "Record a -> Number" "(a = 1; b = 2)") ["stepPart = Extra \"b\""])
    , ("and the type written without ..",         mlFails (taking "Record a -> Number" "(a = 1; b = 2)") ["expectedRefinement = \"Record a -> Number\""])
    , ("open with .., a key more allowed",        mlCompiles (taking "Record a -> Number .." "(a = 1; b = 2)") "{\"out\": {\"a\": 1, \"b\": 2}}")
    , ("a missing key refused by either",         mlFails (taking "Record a -> Number .." "(b = 2)") ["stepPart = Missing \"a\""])
    , ("closed met with a key unlisted, empty",   mlFails (ml [ "let f (r : (Record a -> Text) ∩ Has b) = r"
                                                              , "let out : Document ="
                                                              , "    n = 1" ])
                                                          ["EmptyTypeRequired"])
    , ("open met with it, not",                   mlWarnsWithout (ml [ "let f (r : (Record a -> Text ..) ∩ Has b) = r"
                                                                     , "let out : Document ="
                                                                     , "    n = 1" ])
                                                                 "EmptyType")
    ]
    where
    taking t r = ml [ "let f (r : " <> t <> ") = r"
                    , "let out : Document ="
                    , "    out = f " <> r ]


-- Keys are data: a key holds hyphens, sitter-null, and Has takes a key, never a value's name
keysAsData :: Group
keysAsData = Group "ML Ouro: keys as data"
    [ ("a key with a hyphen, one key",            mlCompiles (ml
          [ "let out : Document ="
          , "  sitter-null = true"
          , "  dealer-null = false" ]) "{\"sitter-null\": true, \"dealer-null\": false}")
    , ("inline too, and as a maplet's key",       mlCompiles (ml
          [ "let f (r : Record sitter-null -> Boolean ..) = (sitter-null = true)"
          , "let out : Document ="
          , "  r = f (sitter-null = false)" ]) "{\"r\": {\"sitter-null\": true}}")
    , ("a value's name still subtracts",          sameML "let f (x : Number) = x-1" "let f (x : Number) = x - 1")
    , ("Has takes a key as written",              mlCompiles (ml
          [ "let r = (classified_as = 1)"
          , "let out : Document ="
          , "  asked = r ∈ Has classified_as" ]) "{\"asked\": true}")
    ]

-- A name's case says its kind: a type's in Big-Kebab-Case, one spelling; a type variable Lean's
typeNames :: Group
typeNames = Group "ML Ouro: type names and type variables"
    [ ("a type's name, every part capitalised",   mlCompiles (ml
          [ "refinement Non-Empty-Text = Text"
          , "let out : Document ="
          , "  r = \"a\" ∈ Non-Empty-Text" ]) "{\"r\": true}")
    , ("a part lowercase is refused",             refusedWith "line 1, col 12" "'Non-empty' is no type's name: a type's name is Big-Kebab-Case, every part capitalised, 'Non-Empty'"
                                                              "refinement Non-empty = Text")
    , ("in a type as well",                       refusedWith "line 1, col 12" "'Aat-term'" "let f (x : Aat-term) = x")
    , ("a variable alone a whole type",           sameML "let f (xs : Array (Number ∩ α)) : α = xs" "let f (xs : Array ((Number) ∩ (α))) : (α) = xs")
    , ("a variable with digits and _ and '",      mlCompiles (ml
          [ "let f (x : a_1) (y : b') : a_1 = x"
          , "let out : Document ="
          , "  one = f 1 \"s\"" ]) "{\"one\": 1}")
    , ("a word is never one",                     mlFails "let f (x : elem) : elem = x\nlet out : Document =\n  one = f 1" ["No refinement", "is named 'Elem'"])
    ]

-- A fn's parameters typed as a definition's are, (n : Number), each asserted of its argument
typedLambdas :: Group
typedLambdas = Group "ML Ouro: a fn's typed parameters"
    [ ("a fn's parameter typed",                   mlCompiles "let out : Document =\n  r = map [ 1 | 2 ] (fn (n : Number) => n + 1)\n" "{\"r\": [2, 3]}")
    , ("beside one untyped",                       mlCompiles "let out : Document =\n  r = fold [ 1 | 2 ] 0 (fn sum (n : Number) => sum + n)\n" "{\"r\": 3}")
    , ("an argument outside it is refused, blamed on the fn", mlFails
          "let out : Document =\n  r = f \"x\"\n  where f = fn (n : Number) => n\n" ["role = ArgumentOf Lambda 1"])
    , ("and the printer writes it so",             printsWith "let f = fn (n : Number) => n\nlet out : Document =\n  r = 1\n" "fn (n : Number) => n")
    ]

-- A type's argument is a value, so a computed one is written as an expression, in parentheses
computedArguments :: Group
computedArguments = Group "ML Ouro: a type's argument computed"
    [ ("a relation given a sum",                   mlCompiles "let out : Document =\n  r = 5 ∈ Gt (limit + 1)\n  where limit = 3\n" "{\"r\": true}")
    , ("in a signature",                           mlCompiles "let f (n : Gt (1 + 1)) = n\nlet out : Document =\n  r = f 3\n" "{\"r\": 3}")
    , ("refusing what is outside it",              mlFails "let f (n : Gt (1 + 1)) = n\nlet out : Document =\n  r = f 2\n" ["RefinementFailed"])
    , ("an argument that errs is the check's error", mlFails "let f (n : Gt (1 / 0)) = n\nlet out : Document =\n  r = f 2\n" ["zero"])
    , ("and the printer writes it so",             printsWith "let limit = 1\nlet f (n : Gt (limit + 1)) = n\nlet out : Document =\n  r = 1\n" "Gt (limit + 1)")
    ]

-- The printer's layout, ouro fmt's: a signature that fits kept on the let's line, a longer one F*'s
printerLayout :: Group
printerLayout = Group "ML Ouro: the printer's layout"
    [ ("a short signature on the let's line",     printsAs
          "let concept (slug : Line) (label : Line) : Record =\n  id = slug\n  _label = label\n"
          [ "let concept (slug : Line) (label : Line) : Record ="
          , "  id     = slug"
          , "  _label = label" ])
    , ("a long one laid out as F*'s",             printsAs
          ( "let acquisition (buyer : Record) (seller : Record) (object : Record) (amount : Number) (currency : Record) : Record =\n"
            <> "  buyer = buyer\n  seller = seller\n" )
          [ "let acquisition (buyer : Record) (seller : Record) (object : Record) (amount : Number) (currency : Record)"
          , "  : Record"
          , "  = buyer  = buyer"
          , "    seller = seller" ])
    ]
    where
    printsAs source expected = withTests 1 . property $
        case printed source of
            Right written -> T.lines (T.strip written) === expected
            Left err      -> annotateShow err >> failure


-- Operators a module defines, ordered by its infix lines: grouped by the edges declared, and
-- refused where two have none, as the built-ins are. A module declares its own operators alone,
-- each once in a program, and no pair both ways.
operators :: Group
operators = Group "ML Ouro: operators, ordered by infix lines"
    [ ("a declared operator, grouped by its edge", sameML (withPlus "let n = 1 <+> 2 * 3")
                                                          (withPlus "let n = 1 <+> (2 * 3)"))
    , ("and by the other edge",                    sameML (withPlus "let n = 1 + 2 <+> 3")
                                                          (withPlus "let n = 1 + (2 <+> 3)"))
    , ("left to right, as its line says",          sameML (withPlus "let n = 1 <+> 2 <+> 3")
                                                          (withPlus "let n = (1 <+> 2) <+> 3"))
    , ("an edge undeclared: stop",                 refusedWith "line 3, col 17" "<+> and ++ have no order between them"
                                                               (withPlus "let n = 1 <+> 2 ++ 3"))
    , ("an operator as a value, in ( )",           mlCompiles (ml
          [ "let out : Document ="
          , "  r = fold [ 1 | 2 ] 0 (+)" ]) "{\"r\": 3}")
    , ("a built-in's declared again: stop",        refusedWith "line 1, col 1" "The operator + is declared twice"
                                                               "infix left (+)")
    , ("another module's operator: stop",          refusedWith "line 1, col 1" "which this module does not define"
                                                               "infix left (<+>)")
    , ("a pair ordered both ways: stop",           refusedWith "line 1, col 1" "<+> and * are each declared tighter than the other"
                                                               (ml [ "infix left (<+>) above ( * ) below ( * )"
                                                                   , "let (<+>) (a : Number) (b : Number) : Number = a" ]))
    ]
    where
    withPlus line = ml [ "infix left (<+>) above (+) below ( * )"
                       , "let (<+>) (a : Number) (b : Number) : Number = a + b"
                       , line ]


-- The round trip, the proof of the switch, ran over every fixture and bundled module: each,
-- converted to ML and read back, was the very tree it was, after Canon, or compiled to the very
-- JSON. They were converted by it, and are ML since; the round trip retired with them.
