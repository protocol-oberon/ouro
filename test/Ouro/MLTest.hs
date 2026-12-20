{-# LANGUAGE OverloadedStrings #-}
module Ouro.MLTest
( layout
, noGuessing
, operators
, closedRecords
, knownMLGaps
, keysAsData
, typeNames
, printerLayout
, typedLambdas
, computedArguments
) where

import           Data.Ouro                   (CompilationResult (..), compile, compileML, defaultOptions, toJSON)
import           Data.Ouro.Lisp.Canon        (canonicalModule)
import           Data.Ouro.Lisp.Module.Types (Module (..))
import           Data.Ouro.Error.Types       (OuroError, OuroWarning)
import qualified Data.Text.Lazy              as TL
import           Utils                       (describe, fixedGap, squash)
import           Data.Ouro.ML.Fixity         (builtinFixities, coherent, groupModule)
import qualified Data.Ouro.ML.Parser         as ML
import           Data.Ouro.ML.Printer        (Conversion (..), convertLisp)
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Hedgehog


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
    , ("closed met with a key unlisted, empty",   mlWarns (ml [ "let f (r : (Record a -> Text) ∩ Has b) = r"
                                                              , "let out : Document ="
                                                              , "    n = 1" ])
                                                          "EmptyType")
    , ("open met with it, not",                   mlWarnsWithout (ml [ "let f (r : (Record a -> Text ..) ∩ Has b) = r"
                                                                     , "let out : Document ="
                                                                     , "    n = 1" ])
                                                                 "EmptyType")
    ]
    where
    taking t r = ml [ "let f (r : " <> t <> ") = r"
                    , "let out : Document ="
                    , "    out = f " <> r ]

-- ML Ouro's known gaps, each as it behaves today (see spec Appendix B)
knownMLGaps :: Group
knownMLGaps = Group "ML Ouro: known gaps"
    [ ("gap 79: a key named as a value's name is translated, and names no key", mlCompiles (ml
          [ "let r = (part = [ (classified_as = [ 1 ]) | (classified_as = [ 2 ]) ])"
          , "let out : Document ="
          , "    direct = image r part classified_as"
          , "    asked  = r ∈ Has part" ]) "{\"direct\": [], \"asked\": true}")
    , ("gap 79 (fixed, Has): so Has names a key no record has", fixedGap $ mlCompiles (ml
          [ "let r = (classified_as = 1)"
          , "let out : Document ="
          , "    asked = r ∈ Has classified_as" ]) "{\"asked\": false}")
    , ("gap 80 (fixed): a key with a hyphen has no spelling, read as a subtraction", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "    sitter-null = true" ]))
    , ("gap 81 (fixed): a value's name alone is no type, a or count", fixedGap $ mlFailsToParse
          "let f (xs : Array (Number ∩ α)) : α = xs")
    , ("gap 82 (fixed): an error in a parameter's type is reported at its (", fixedGap $ refusedWith "line 1, col 7" "unexpected '('"
          "let f (x : Array ]) = x")
    , ("gap 83: a lone maplet type converts closed, its record type without ..", withTests 1 . property $
          case convertLisp "p.ouro" "(define/refinement p <r ⊢ <k ↦ number>>)" of
              Right (Conversion converted _) -> do
                                                annotate (T.unpack converted)
                                                assert ("Record k -> Number" `T.isInfixOf` converted)
                                                assert (not (".." `T.isInfixOf` converted))
              Left err                       -> annotateShow err >> failure)
    , ("gap 84 (fixed): a boolean has no spelling in a type", fixedGap $ mlFailsToParse "let f (x : true) = x")
    , ("gap 85 (fixed, with gap 114): in a set-builder, x ∈ Has k and x ∈ ( … ) is refused", fixedGap $ mlFailsToParse (ml
          [ "refinement P = <w ∈ Record : w ∈ Has a and w ∈ (Record a -> Number ..)>" ]))
    , ("gap 88: a parameter typed by the type of its own name, (root : Root), is refused", mlFails (ml
          [ "refinement Root = Record id -> Text .."
          , "let f (root : Root) : Text = \"a root\""
          , "let out : Document ="
          , "  one = f (id = \"x\")" ]) ["names it"])
    , ("gap 89: a number has no exponent, 1e308",  mlFailsToParse "let g : Document =\n  big = 1e308\n")
    , ("gap 93: a number has no minus, -1",        mlFailsToParse "let g : Document =\n  a = -1\n")
    , ("gap 98 (fixed): a text has no \\r escape, read as r", fixedGap $ mlCompiles "let out : Document =\n  r = \"a\\rb\"\n" "{\"r\": \"arb\"}")
    , ("a text's escapes, \\r among them",         mlCompiles "let out : Document =\n  r = \"a\\rb\\tc\\\"d\\\\e\"\n" "{\"r\": \"a\\rb\\tc\\\"d\\\\e\"}")
    , ("and a code point, \\u{2028}",              mlCompiles "let out : Document =\n  r = \"a\\u{2028}b\\u{1}c\"\n" "{\"r\": \"a\x2028\&b\\u0001c\"}")
    , ("an escape it does not know is refused",    mlFailsToParse "let out : Document =\n  r = \"a\\qb\"\n")
    , ("and the conversion writes the Lisp's so",  withTests 1 . property $
          case convertLisp "p.ouro" "(document g (:r \"a\\rb\\x2028\\&c\"))" of
              Right (Conversion converted _) -> annotate (T.unpack converted) >> assert ("\"a\\rb\\u{2028}c\"" `T.isInfixOf` converted)
              Left err                       -> annotateShow err >> failure)
    , ("gap 95 (fixed): .. right before a set-builder's > is refused", fixedGap $ mlFailsToParse openBeforeClose)
    , ("an open record type ends a set-builder",   mlCompiles openBeforeClose "{\"r\": true}")
    , ("gap 96 (fixed): a qualified type after ∈ is refused", fixedGap $ mlFailsToParse qualifiedAsked)
    , ("a qualified type is asked",                mlCompiles qualifiedAsked "{\"r\": true}")
    , ("gap 97 (fixed): x == \"print\" in a body is read as Eq \"print\", not its singleton", fixedGap $ mlWarns (ml
          [ "refinement Kind ="
          , "  doc \"A kind.\""
          , "  <x ∈ Text : x == \"print\" or x == \"painting\">"
          , "let out : Document ="
          , "  ok = 1" ]) "Eq \\\"print\\\"")
    , ("a text compared is its singleton",         mlWarns (ml
          [ "refinement Kind ="
          , "  doc \"A kind.\""
          , "  <x ∈ Text : x == \"print\" or x == \"painting\">"
          , "let out : Document ="
          , "  ok = 1" ]) "\\\"print\\\" \\8746 \\\"painting\\\"")
    , ("gap 94 (fixed): a where after a nested record's own is refused", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  y     = x"
          , "  inner ="
          , "    z = x"
          , "    where x = \"inner\""
          , "  where x = \"outer\"" ]))
    , ("gap 94 (fixed): alone, a nested record's where scopes over the whole document, silently", fixedGap $ mlCompiles (ml
          [ "let out : Document ="
          , "  y     = x"
          , "  inner ="
          , "    z = x"
          , "    where x = \"inner\"" ]) "{\"y\": \"inner\", \"inner\": {\"z\": \"inner\"}}")
    , ("gap 131 (fixed): λ is not read as fn, but as a name", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = inc 1"
          , "  where inc = λ x => x + 1" ]))
    , ("gap 130: an array pattern holds binders only, a literal element refused", mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = [ 2 + 4 | 3 ] | [ 6 | ?x ] = x"
          , "                    | otherwise = 0" ]))
    , ("gap 90 (fixed): an import has no other name, as", fixedGap $ mlFailsToParse "import aat/currency/iso as currency_iso\nlet g : Document =\n  r = 1\n")
    , ("an import under another name, as",         mlCompiles "import aat/currency/iso as currency_iso\nlet out : Document =\n  r = currency_iso/us_dollars\n"
                                                   "{\"r\": {\"id\": \"http://vocab.getty.edu/aat/300411994\", \"type\": \"Currency\", \"_label\": \"US Dollars\", \"notation\": \"USD\"}}")
    , ("and the conversion writes it so",          withTests 1 . property $
          case convertLisp "p.ouro" "(import aat/currency/iso as currency-iso)\n(document g (:r 1))" of
              Right (Conversion converted unspelt) -> do
                                                      annotate (T.unpack converted)
                                                      assert ("import aat/currency/iso as currency_iso\n" `T.isPrefixOf` converted && null unspelt)
              Left err                             -> annotateShow err >> failure)
    , ("gap 92: a fn of no parameters converts unlisted, to fn =>", withTests 1 . property $
          case convertLisp "p.ouro" "(document g (let ($f (fn () 1)) (:r (f))))" of
              Right (Conversion converted unspelt) -> do
                                                      annotate (T.unpack converted)
                                                      assert ("fn  =>" `T.isInfixOf` converted && null unspelt)
              Left err                             -> annotateShow err >> failure)
    , ("gap 92: a let of several bodies converts unlisted, its binder raw", withTests 1 . property $
          case convertLisp "p.ouro" "(document g (:r (let ($a 1) a a)))" of
              Right (Conversion converted unspelt) -> do
                                                      annotate (T.unpack converted)
                                                      assert ("%binder" `T.isInfixOf` converted && null unspelt)
              Left err                             -> annotateShow err >> failure)
    , ("gap 91: has r _label, as the converter writes the Lisp's, is refused", mlFailsToParse (ml
          [ "refinement Labelled = <r ∈ Record : has r _label>"
          , "let out : Document ="
          , "  ok = 1" ]))
    , ("gap 99 (fixed): a key beginning with @ after an inline record's first pair is refused", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = (a = 1; @id = 2)" ]))
    , ("gap 100 (fixed): a let right of column 1 is read as a definition of its own", fixedGap $ mlCompiles (ml
          [ "let a = 1"
          , "  let b = 2"
          , "let out : Document ="
          , "  r = b" ]) "{\"r\": 2}")
    , ("gap 101 (fixed, its name): a refinement is no argument in an expression, asks Big", fixedGap $ mlFailsToParse (ml
          [ "refinement Big = Gt 10"
          , "let out : Document ="
          , "  r = filter [ 5 | 50 ] (asks Big)" ]))
    , ("gap 101 (fixed): a built-in refinement is no value, asks Number", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = forall [ 1 ] (asks Number)" ]) ["'number' is not bound here"])
    , ("gap 101 (fixed): a type applied, given as a value, is a call, asks (Gt 1)", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = forall [ 2 ] (asks (Gt 1))" ]) ["gt takes two operands"])
    , ("gap 106 (fixed): input ending inside a form is refused as a line offside",
          fixedGap $ refusedWith "line 2, col 1" "This line is at column 1, but it goes on the item above it" (ml [ "let n = (1 + 2" ]))
    , ("gap 107 (fixed): a token left over mid-line is refused as a definition right of column 1",
          fixedGap $ refusedWith "line 1, col 9" "a module's definitions begin at column 1" "import a//b")
    , ("gap 108 (fixed): a pair with no value, at the input's end, is an unknown parse error",
          fixedGap $ refusedWith "line 3, col 1" "unknown parse error" (ml [ "let r =", "  a =" ]))
    , ("gap 109 (fixed): a refinement named in lower case is refused naming nothing expected",
          fixedGap $ refusedWith "line 1, col 12" "unexpected 'b'\"" "refinement big = Gt 10")
    , ("gap 110 (fixed): an export's name left of the first is refused as a definition right of column 1",
          fixedGap $ refusedWith "line 2, col 3" "a module's definitions begin at column 1" (ml [ "export a", "  b", "let a = 1", "let b = 2" ]))
    , ("gap 111 (fixed): pairs between bars in an array are read as a case on the first's value", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = [key = 1 | key2 = 2]" ]) ["terminal 'otherwise'"])
    , ("gap 113 (fixed): a let bound to a fn is a constant, and a call of it refused", fixedGap $ mlFails (ml
          [ "let add_one = fn n => n + 1"
          , "let out : Document ="
          , "  r = add_one 2" ]) ["IncorrectArity"])
    , ("gap 114 (fixed): a ) before an operator's character is refused, closing a set-builder", fixedGap $ mlFailsToParse (ml
          [ "refinement R = <r ∈ Number : (r == 2)>"
          , "let out : Document ="
          , "  r = 1" ]))
    , ("gap 115 (fixed): a built-in given a record holding an error reports a type failure, not the error", fixedGap $ mlFails (ml
          [ "import std/record"
          , "let out : Document ="
          , "  r = record/adjoin (k = 1) (k = 2; k = 3)" ]) ["expectedRefinement = \"Data \\8745 Record\", actualRefinement = \"Record\""])
    , ("gap 116: parts read by a case's value, an argument, are not seen to go down", mlFails (ml
          [ "refinement Labelled ="
          , "  doc \"d\""
          , "  <r ∈ Record : forall (r | Record part -> ?ps .. = ps | otherwise = [ ]) (fn p => p ∈ Labelled)>"
          , "let out : Document ="
          , "  a = (part = [ ]) ∈ Labelled" ]) ["might never finish"])
    , ("gap 117 (fixed): a where alone on its line, its bindings at its column, after an expression is refused", fixedGap $ mlFailsToParse (ml
          [ "let f x ="
          , "  y + 1"
          , "  where"
          , "  y = x"
          , "let out : Document ="
          , "  r = f 1" ]))
    , ("gap 118: a record type naming a key twice is refused as no type, at its first column, the key unnamed",
          refusedWith "line 1, col 12" "This is not a type." "let f (r : Record k -> Text; k -> Number) = r")
    , ("gap 119: a chained ∖ is refused as an unexpected sign, its rule unsaid",
          refusedWith "line 1, col 25" "unexpected '\\8726'" "let f (x : Value ∖ Text ∖ Number) = x")
    , ("gap 120: a record of includes alone is read as an array, and a record included refused", mlFails (ml
          [ "let out : Document ="
          , "  r = (include (a = 1); include (b = 2))" ]) ["a valid Array (or Function resolving to an Array) to inlay"])
    , ("gap 121: a text never closed runs to the input's end, reported there, not at its opening quote",
          refusedWith "line 4, col 1" "unexpected end of input" (ml [ "let out : Document =", "  r = \"open", "  s = 1" ]))
    , ("gap 122: a range in steps, the Lisp's (2 4 .. 10), has no ML spelling", mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = [2 | 4 .. 10]" ]))
    , ("gap 123: a guard takes a number bare but not a truth value, When false refused",
          refusedWith "line 2, col 16" "unexpected 'f'" (ml [ "let out : Document =", "  r = 1 | When false = \"a\"", "        | otherwise = \"c\"" ]))
    , ("gap 124: an import's name may hold a '/'",
          mlCompiles (ml [ "import linked_art/base as a/b", "let out : Document =", "  r = 1" ]) "{\"r\": 1}")
    , ("gap 125: an empty export is refused as an unknown parse error",
          refusedWith "line 2, col 1" "unknown parse error" (ml [ "export", "let out : Document =", "  r = 1" ]))
    , ("gap 125: as is a let with no value",
          refusedWith "line 2, col 1" "unknown parse error" (ml [ "let f =", "let out : Document =", "  r = 1" ]))
    , ("gap 126: an import with no module is refused as a line out of its column",
          refusedWith "line 2, col 1" "This line is at column 1" (ml [ "import", "let out : Document =", "  r = 1" ]))
    , ("gap 126: and one with as and no name",
          refusedWith "line 2, col 1" "This line is at column 1" (ml [ "import linked_art/base as", "let out : Document =", "  r = 1" ]))
    , ("gap 127: a module path's empty part is refused as an unexpected '/', the empty part unnamed",
          refusedWith "line 1, col 9" "unexpected '/'" (ml [ "import a//b", "let out : Document =", "  r = 1" ]))
    , ("gap 128: a closed record type's last key takes a ∪ after it, so the second record is no branch", mlCompiles (ml
          [ "refinement Two ="
          , "  Record leaf -> Number ∪ Record other -> Text"
          , "let out : Document ="
          , "  a = (other = \"x\") ∈ Two"
          , "  b = (leaf = (other = \"x\")) ∈ Two" ]) "{\"a\": false, \"b\": true}")
    , ("a parameter may be typed Function", mlCompiles (ml
          [ "let f (p : Function) ="
          , "  doc \"d\""
          , "  1"
          , "let out : Document ="
          , "  a = 1" ]) "{\"a\": 1}")
    , ("gap 129: a constant nothing uses holds an error, unreported", mlCompiles (ml
          [ "let unused = 1 :: Text"
          , "let out : Document ="
          , "  r = 1" ]) "{\"r\": 1}")
    , ("but a where's binding nothing uses is reported", mlFails (ml
          [ "let out : Document ="
          , "  r = 1"
          , "  where unused = 1 :: Text" ]) ["expectedRefinement = \"Text\""])
    , ("gap 128: in ( ), each record is a branch", mlCompiles (ml
          [ "refinement Two ="
          , "  (Record leaf -> Number) ∪ (Record other -> Text)"
          , "let out : Document ="
          , "  a = (other = \"x\") ∈ Two" ]) "{\"a\": true}")
    , ("gap 105: a document of several lines is refused with a hint in the Lisp's syntax", mlFails (ml
          [ "let f r = r"
          , "let out : Document ="
          , "  f"
          , "  a = 1" ]) ["(document out (:key value ...))"])
    , ("gap 105: and date + duration is warned of as the Lisp's (+ date duration)", mlWarns (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) + days 2" ]) "(+ date duration)")
    , ("gap 105: and a body of two results is hinted to return the Lisp's array (1 2)", mlFails (ml
          [ "let f x ="
          , "  1"
          , "  2"
          , "let out : Document ="
          , "  r = f 1" ]) ["(1 2) instead of 1 2"])
    , ("gap 104: a type naming the caller's refinement, given to another module's function, is not found there", mlFails (ml
          [ "refinement Big = Gt 10"
          , "let out : Document ="
          , "  r = filter [ 50 | \"a\" ] (asks (Big ∪ Text))" ]) ["No refinement of this module, and no built-in refinement, is named 'Big'"])
    , ("gap 102 (fixed): pairs on one line outside ( ) are refused as a line out of its block",
          fixedGap $ refusedWith "line 1, col 15" "This line is at column 15, but the lines of the block above it are at column 9"
                      "let r = a = 1 b = 2")
    , ("gap 103 (fixed): a line at its block's column, offside, is refused in Megaparsec's words",
          fixedGap $ refusedWith "line 2, col 9" "this line is at column 9, not right of 9" (ml [ "let r = [ 1", "        | 2 ]" ]))
    , ("gap 87 (fixed): an export cannot name a refinement as a type", fixedGap $ mlFailsToParse exportsTitled)
    , ("an export names a refinement as a type",  mlCompiles exportsTitled "{\"titled\": true}")
    , ("and the conversion writes it so",         withTests 1 . property $
          case convertLisp "p.ouro" "(export titled)\n(define/refinement titled <r ⊢ record>)" of
              Right (Conversion converted _) -> annotate (T.unpack converted) >> assert ("export Titled\n" `T.isPrefixOf` converted)
              Left err                       -> annotateShow err >> failure)
    ]
    where
    openBeforeClose = ml
        [ "refinement Labelled = <r ∈ Record : r ∈ Record label -> Text ..>"
        , "let out : Document ="
        , "  r = (label = \"a\") ∈ Labelled" ]
    qualifiedAsked = ml
        [ "let out : Document ="
        , "  r = \"Amsterdam\" ∈ text/Contains \"dam\"" ]
    exportsTitled = ml
        [ "export Titled"
        , "refinement Titled = Record _label -> Text .."
        , "let out : Document ="
        , "  titled = (_label = \"A\") ∈ Titled" ]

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
    , ("a value pattern heading a branch, listed unspelt", withTests 1 . property $
          case convertLisp "p.ouro" "(define/procedure f (s) (case s ((:found () ?..rest) true) (otherwise false)))" of
              Right (Conversion _ unspelt) -> map snd unspelt === ["a value pattern heading a case branch"]
              Left err                     -> annotateShow err >> failure)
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
    , ("and the conversion writes it so",          withTests 1 . property $
          case convertLisp "p.ouro" "(define/constant f (fn (<n ⊢ number>) n))" of
              Right (Conversion converted unspelt) -> do
                                                      annotate (T.unpack converted)
                                                      assert ("fn (n : Number) => n" `T.isInfixOf` converted && null unspelt)
              Left err                             -> annotateShow err >> failure)
    ]

-- A type's argument is a value, so a computed one is written as an expression, in parentheses
computedArguments :: Group
computedArguments = Group "ML Ouro: a type's argument computed"
    [ ("a relation given a sum",                   mlCompiles "let out : Document =\n  r = 5 ∈ Gt (limit + 1)\n  where limit = 3\n" "{\"r\": true}")
    , ("in a signature",                           mlCompiles "let f (n : Gt (1 + 1)) = n\nlet out : Document =\n  r = f 3\n" "{\"r\": 3}")
    , ("refusing what is outside it",              mlFails "let f (n : Gt (1 + 1)) = n\nlet out : Document =\n  r = f 2\n" ["RefinementFailed"])
    , ("an argument that errs is the check's error", mlFails "let f (n : Gt (1 / 0)) = n\nlet out : Document =\n  r = f 2\n" ["zero"])
    , ("and the conversion writes it so",          withTests 1 . property $
          case convertLisp "p.ouro" "(define/procedure f (<n ⊢ (gt (+ limit 1))>) n)" of
              Right (Conversion converted unspelt) -> do
                                                      annotate (T.unpack converted)
                                                      assert ("Gt (limit + 1)" `T.isInfixOf` converted && null unspelt)
              Left err                             -> annotateShow err >> failure)
    ]

-- The printer's layout: a signature that fits kept on the let's line, a longer one F*'s; imports by root
printerLayout :: Group
printerLayout = Group "ML Ouro: the printer's layout"
    [ ("a short signature on the let's line",     convertsTo
          "(define/procedure concept ⊢ record (<slug ⊢ line> <label ⊢ line>) (:id slug :_label label))"
          [ "let concept (slug : Line) (label : Line) : Record ="
          , "  id     = slug"
          , "  _label = label" ])
    , ("a long one laid out as F*'s",             convertsTo
          ( "(define/procedure acquisition ⊢ record (<buyer ⊢ record> <seller ⊢ record> <object ⊢ record>"
            <> " <amount ⊢ number> <currency ⊢ record>) (:buyer buyer :seller seller))" )
          [ "let acquisition (buyer : Record) (seller : Record) (object : Record) (amount : Number) (currency : Record)"
          , "  : Record"
          , "  = buyer  = buyer"
          , "    seller = seller" ])
    , ("make record with pairs is the record",    convertsAlike "(document g (:r (make record :type \"Person\" :n 1)))")
    , ("a case stating its type, (x | …) :: T",   convertsAlike
          "(define/procedure k (<n ⊢ number>) (case ⊢ text n ((gt 3) \"big\") (otherwise \"small\"))) (document g (:r (k 5)))")
    , ("a case inside a fn, on one line",         convertsAlike
          "(document g (let ($k (fn (n) (case n ((gt 3) \"big\") (otherwise \"small\")))) (:r (k 5))))")
    , ("imports grouped by root",                 convertsTo
          "(import linked-art/base) (import linked-art/vocab) (import aat/place-type) (import std/text)"
          [ "import linked_art/base"
          , "import linked_art/vocab"
          , ""
          , "import aat/place_type"
          , ""
          , "import std/text" ])
    ]
    where
    convertsTo source expected = withTests 1 . property $
        case convertLisp "p.ouro" source of
            Right (Conversion converted _) -> T.lines (T.strip converted) === expected
            Left err                       -> annotateShow err >> failure

    -- A Lisp program converted with nothing unspelt, and its ML compiling to the same document
    convertsAlike source = withTests 1 . property $
        case convertLisp "p.ouro" source of
            Right (Conversion converted []) -> do
                annotate (T.unpack converted)
                case (compile "p.ouro" "g" source, compileML "p.ouro" "g" converted) of
                    (CompilationSuccess _ fromLisp, CompilationSuccess _ fromML) -> fromML === fromLisp
                    (fromLisp, fromML)                                           -> annotate (describe fromLisp) >> annotate (describe fromML) >> failure
            Right (Conversion _ unspelt)    -> annotateShow unspelt >> failure
            Left err                        -> annotateShow err >> failure

mlFailsToParse :: Text -> Property
mlFailsToParse source = withTests 1 . property $
    case compileML "gap.ouro" "out" source of
        CompilationFailure _ errs -> annotateShow errs >> assert (any (T.isInfixOf "Syntax" . T.pack . show) errs)
        CompilationSuccess _ ast  -> annotateShow ast >> failure

-- An ML program compiled for its document out, and its JSON; or its errors, or warnings, mentioning each text
mlCompiles :: Text -> Text -> Property
mlCompiles source expected = withTests 1 . property $
    case compileML "closed.ouro" "out" source of
        CompilationSuccess _ ast  -> squash (TL.toStrict (toJSON defaultOptions ast)) === squash expected
        CompilationFailure _ errs -> annotateShow errs >> failure

mlFails :: Text -> [Text] -> Property
mlFails source messages = withTests 1 . property $
    case compileML "closed.ouro" "out" source of
        CompilationFailure _ errs -> do
                                     annotateShow errs
                                     assert (all (\m -> any (T.isInfixOf m . T.pack . show) errs) messages)
        CompilationSuccess _ ast  -> annotateShow ast >> failure

mlWarns, mlWarnsWithout :: Text -> Text -> Property
mlWarns source message = mlWarning source (any (T.isInfixOf message . T.pack . show))
mlWarnsWithout source message = mlWarning source (not . any (T.isInfixOf message . T.pack . show))

mlWarning :: Text -> ([OuroWarning] -> Bool) -> Property
mlWarning source holds = withTests 1 . property $
    case compileML "closed.ouro" "out" source of
        CompilationSuccess warnings _ -> annotateShow warnings >> assert (holds warnings)
        CompilationFailure _ errs     -> annotateShow errs >> failure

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


-- An ML program refused at a place, with a message saying what is wrong
refusedWith :: Text -> Text -> Text -> Property
refusedWith place message source = withTests 1 . property $
    case readML "layout.ouro" source of
        Left err -> do
                    annotateShow err
                    assert (place `T.isInfixOf` T.pack (show err) && message `T.isInfixOf` T.pack (show err))
        Right _  -> annotate "parsed" >> failure


-- Two ML programs, read and made canonical, the same tree without positions
sameML :: Text -> Text -> Property
sameML one other = withTests 1 . property $
    case (canonicalModule <$> readML "one.ouro" one, canonicalModule <$> readML "other.ouro" other) of
        (Right a, Right b) -> erased a === erased b
        (Left err, _)      -> annotate ("first: " <> show err) >> failure
        (_, Left err)      -> annotate ("second: " <> show err) >> failure

-- An ML module read as the compiler reads one: parsed, then its operator chains grouped by the
-- order in scope, here the built-ins', these programs importing no operator
readML :: FilePath -> Text -> Either OuroError Module
readML file source = do
    parsed <- ML.parseModule file source
    coherent builtinFixities parsed
    groupModule builtinFixities parsed

-- A module shown with its positions set aside
erased :: Module -> Text
erased = strip . T.pack . show
    where
    strip t = case T.breakOn "SourcePos {" t of
        (before, rest) | T.null rest -> before
                       | otherwise   -> before <> "@" <> strip (T.drop 1 (T.dropWhile (/= '}') rest))

ml :: [Text] -> Text
ml = T.unlines
