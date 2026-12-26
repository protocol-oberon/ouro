{-# LANGUAGE GADTs             #-}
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

import           Data.Text                                 (Text)
import qualified Data.Text                                 as T
import qualified Data.Text.Lazy                            as TL
import           Hedgehog
import           Language.Ouroboros                        (CompilationResult (..), compile, defaultOptions, toJSON)
import           Language.Ouroboros.Internal.Canon         (canonicalModule)
import           Language.Ouroboros.Internal.Core.Error    (OuroError, OuroWarning)
import           Language.Ouroboros.Internal.Core.Module   (FunctionKind (..), HigherExpression (..), Module (..),
                                                            SomeFunction (..))
import           Language.Ouroboros.Internal.Syntax.Fixity (builtinFixities, coherent, groupModule)
import           Language.Ouroboros.Internal.Syntax.Format (printDecl)
import qualified Language.Ouroboros.Internal.Syntax.Parser as ML
import qualified Language.Ouroboros.Internal.Types         as R
import           Utils                                     (fixedGap, squash)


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

-- ML Ouro's known gaps, each as it behaves today, numbered as the changelog cites them
knownMLGaps :: Group
knownMLGaps = Group "ML Ouro: known gaps"
    [ ("gap 79: a key named as a value's name is translated, and names no key", mlCompiles (ml
          [ "let r = (part = [ (classified_as = [ 1 ]) | (classified_as = [ 2 ]) ])"
          , "let out : Document ="
          , "    direct = image r part classified_as"
          , "    asked  = r ∈ Has part" ]) "{\"direct\": [], \"asked\": true}")
    , ("gap 79: so has's key, a reserved word, is refused as a name", mlFails (ml
          [ "let out : Document ="
          , "    r = has (the = 1) the" ]) ["'the' is reserved"])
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
    , ("gap 84 (fixed): a boolean has no spelling in a type", fixedGap $ mlFailsToParse "let f (x : true) = x")
    , ("gap 85 (fixed, with gap 114): in a set-builder, x ∈ Has k and x ∈ ( … ) is refused", fixedGap $ mlFailsToParse (ml
          [ "refinement P = <w ∈ Record : w ∈ Has a and w ∈ (Record a -> Number ..)>" ]))
    , ("gap 88: a parameter typed by the type of its own name, (root : Root), is refused", mlFails (ml
          [ "refinement Root = Record id -> Text .."
          , "let f (root : Root) : Text = \"a root\""
          , "let out : Document ="
          , "  one = f (id = \"x\")" ]) ["names it"])
    , ("gap 89 (fixed): a number has no exponent, 1e308", fixedGap $ mlFailsToParse "let g : Document =\n  big = 1e308\n")
    , ("gap 93: a number has no minus, -1",        mlFailsToParse "let g : Document =\n  a = -1\n")
    , ("gap 98 (fixed): a text has no \\r escape, read as r", fixedGap $ mlCompiles "let out : Document =\n  r = \"a\\rb\"\n" "{\"r\": \"arb\"}")
    , ("a text's escapes, \\r among them",         mlCompiles "let out : Document =\n  r = \"a\\rb\\tc\\\"d\\\\e\"\n" "{\"r\": \"a\\rb\\tc\\\"d\\\\e\"}")
    , ("and a code point, \\u{2028}",              mlCompiles "let out : Document =\n  r = \"a\\u{2028}b\\u{1}c\"\n" "{\"r\": \"a\x2028\&b\\u0001c\"}")
    , ("an escape it does not know is refused",    mlFailsToParse "let out : Document =\n  r = \"a\\qb\"\n")
    , ("and the printer writes them so",           printsWith "let out : Document =\n  r = \"a\\rb\\u{2028}c\"\n" "\"a\\rb\\u{2028}c\"")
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
      -- Fixed by reading λ as fn; λ is now kept for λx. e, so it is refused, as itself, never a name
    , ("gap 131 (fixed): λ is not read as fn, but as a name", refusedWith "line 3, col 15" "is kept for a function" (ml
          [ "let out : Document ="
          , "  r = inc 1"
          , "  where inc = λ x => x + 1" ]))
    , ("gap 130 (fixed): an array pattern holds binders only, a literal element refused", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = [ 2 + 4 | 3 ] | [ 6 | ?x ] = x"
          , "                    | otherwise = 0" ]))
    , ("gap 90 (fixed): an import has no other name, as", fixedGap $ mlFailsToParse "import aat/currency/iso as currency_iso\nlet g : Document =\n  r = 1\n")
    , ("an import under another name, as",         mlCompiles "import aat/currency/iso as currency_iso\nlet out : Document =\n  r = currency_iso/us_dollars\n"
                                                   "{\"r\": {\"id\": \"http://vocab.getty.edu/aat/300411994\", \"type\": \"Currency\", \"_label\": \"US Dollars\", \"notation\": \"USD\"}}")
    , ("and the printer writes it so",             printsWith "import aat/currency/iso as currency_iso\nlet out : Document =\n  r = 1\n"
                                                   "import aat/currency/iso as currency_iso\n")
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
    , ("gap 132 (fixed): an import qualified define is refused, for the Lisp's define/ keywords ML has none of", fixedGap $ mlFails (ml
          [ "import lib/define"
          , "let out : Document ="
          , "  r = 1" ]) ["which begins the keywords define/procedure"])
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
    , ("gap 105 (fixed): a document of several lines is refused with a hint in the Lisp's syntax", fixedGap $ mlFails (ml
          [ "let f r = r"
          , "let out : Document ="
          , "  f"
          , "  a = 1" ]) ["(document out (:key value ...))"])
    , ("such a document is hinted to write its pairs as a record's lines", mlFails (ml
          [ "let f r = r"
          , "let out : Document ="
          , "  f"
          , "  a = 1" ]) ["Perhaps write its pairs as the record's lines below the =, each key = value"])
    , ("gap 105 (fixed): and date + duration is warned of as the Lisp's (+ date duration)", fixedGap $ mlWarns (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) + days 2" ]) "(+ date duration)")
    , ("gap 105 (fixed): and a body of two results is hinted to return the Lisp's array (1 2)", fixedGap $ mlFails (ml
          [ "let f x ="
          , "  1"
          , "  2"
          , "let out : Document ="
          , "  r = f 1" ]) ["(1 2) instead of 1 2"])
    , ("a body of two results is hinted to return an array of them", mlFails (ml
          [ "let f x ="
          , "  1"
          , "  2"
          , "let out : Document ="
          , "  r = f 1" ]) ["[ 1 | 2 ] instead of 1 and 2"])
    , ("gap 104: a type naming the caller's refinement, given to another module's function, is not found there", mlFails (ml
          [ "refinement Big = Gt 10"
          , "let out : Document ="
          , "  r = filter [ 50 | \"a\" ] (asks (Big ∪ Text))" ]) ["No refinement of this module, and no built-in refinement, is named 'Big'"])
    , ("gap 133 (fixed): + of a text is refused as no number, naming no ++", fixedGap $ mlFailsWithout (ml
          [ "let out : Document ="
          , "  r = \"Type \" + 1" ]) "++")
    , ("gap 133 (fixed): nor does - of a date name shift/backward", fixedGap $ mlFailsWithout (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) - days 2" ]) "shift/backward")
    , ("gap 134: a refusal writes a type variable a as A", mlFails (ml
          [ "let ts (p : Record timespan -> (?t : a) ..) : a = t"
          , "let out : Document ="
          , "  r = ts (label = 1)" ]) ["expectedRefinement = \"Record timespan -> (?t : A) ..\""])
    , ("gap 135: a refinement and a procedure differing only in case are one name defined twice", mlFails (ml
          [ "refinement Produced = Record produced_by -> (Record ..) .."
          , "let produced (o : Record produced_by -> (?p : a) ..) : a = p"
          , "let out : Document ="
          , "  r = 1" ]) ["defined more than once"])
    , ("gap 137: a keyword bound by a where is refused as expecting a '/', not named a keyword",
          refusedWith "line 3, col 12" "expecting '/'" (ml [ "let out : Document =", "  r = x", "  where and = 1; x = 2" ]))
    , ("gap 137: and a keyword as a parameter as an unexpected 'f'",
          refusedWith "line 1, col 8" "unexpected 'f'" (ml [ "let f (fn : Number) : Number = fn", "let out : Document =", "  r = f 1" ]))
    , ("gap 45 (fixed): a binding of adjoin is ignored at a call", fixedGap $ mlCompiles (ml
          [ "let out : Document ="
          , "  r = adjoin [ 1 ] 2"
          , "  where adjoin = fn x => 1" ]) "{\"r\": [1, 2]}")
    , ("a binding of adjoin is called as any binding is", mlCompiles (ml
          [ "let out : Document ="
          , "  r = adjoin 2"
          , "  where adjoin = fn x => x + 1" ]) "{\"r\": 3}")
    , ("gap 138 (fixed): adjoin's hint writes adjoin r (k = v), which adjoin refuses", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = adjoin (a = 1) (b = 2)" ]) ["elements, which adjoin adds to an Array", "adjoin r (classified_as = t)"])
    , ("gap 139 (fixed): a refinement named as a built-in is silently ignored, the built-in asked",
          fixedGap $ mlCompiles (ml
          [ "refinement Text ="
          , "  doc \"Numbers, by this module's own name.\""
          , "  Number"
          , "let out : Document ="
          , "  a = \"a\" ∈ Text"
          , "  b = 1 ∈ Text" ]) "{\"a\": true, \"b\": false}")
    , ("it is refused at its name",
          refusedWith "line 1, col 12" "'Text' is a built-in refinement: name the refinement otherwise" (ml
          [ "refinement Text ="
          , "  doc \"Numbers, by this module's own name.\""
          , "  Number" ]))
    , ("gap 140: a fraction where a natural is required is told what an integer is, -1 among them", mlFails (ml
          [ "let out : Document ="
          , "  a = 1.5 :: Natural" ]) ["a number with a fraction", "An integer is a whole number, finite: -1, 0, 42"])
    , ("gap 146 (fixed): null is an ordinary name, defined and read as any other", fixedGap $ mlCompiles (ml
          [ "let null = 1"
          , "let out : Document ="
          , "  a = null" ]) "{\"a\": 1}")
    , ("null is no value, refused where it is written", refusedWith "line 2, col 7" "null is no value in Ouro" (ml
          [ "let out : Document ="
          , "  a = null" ]))
    , ("and no name", refusedWith "line 1, col 5" "absence is structure" (ml
          [ "let null = 1" ]))
    , ("but a name beginning with it is a name, and a key may be it", mlCompiles (ml
          [ "let null_result = 1"
          , "let out : Document ="
          , "  null = null_result" ]) "{\"null\": 1}")
    , ("gap 145 (fixed): an error inside a parenthesised type is reported at its parenthesis",
          fixedGap $ refusedWith "line 1, col 29" "(Array" "let f (p : Record makers -> (Array Text ∩ <0 -> Text>) ..) = 1")
    , ("an error inside a parenthesised type is reported where it is",
          refusedWith "line 1, col 43" "<0 -> " "let f (p : Record makers -> (Array Text ∩ <0 -> Text>) ..) = 1")
    , ("and a type in parentheses after a key is read",
          mlCompiles (ml [ "let f (p : Record makers -> (Array Text ∩ Size (Gt 0)) ..) : Number = 1"
                         , "let out : Document ="
                         , "  a = f (makers = [ \"Rembrandt\" ])" ]) "{\"a\": 1}")
    , ("gap 148: a refinement naming itself with no key between is refused as a function's recursion", mlFails (ml
          [ "refinement Loop ="
          , "  doc \"Names itself with no key between.\""
          , "  Loop ∩ Text"
          , "let x : Loop = \"a\""
          , "let out : Document = (v = x)" ])
          ["'loop' calls itself", "a recursive function call", "through map"])
    , ("gap 144: a record type inside a union is rendered without its parentheses", withTests 1 . property $
          R.renderType (R.Union (R.RecordOf R.Closed [("begin", year), ("end", year)]) (R.RecordOf R.Closed [("end", year)]))
              === "Record begin -> Year; end -> Year ∪ Record end -> Year")
    , ("gap 143: a conserving call's result outside is blamed on the assertion, its conservation on the body", mlFails (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let later (x : a) : a ="
          , "  doc \"A century after.\""
          , "  x + 100"
          , "let out : Document ="
          , "  a = later 2063 :: Year" ])
          ["role = Assertion", "they are Year, so its result should be too"])
    , ("gap 142: a parameter named alone in a later one's type is shown as the caller's value", mlFails (ml
          [ "let span (begun : Number) (ended : Gt begun) : Number = ended"
          , "let out : Document ="
          , "  a = span 1863 1862" ]) ["expectedRefinement = \"Gt 1863\""])
    , ("gap 142 (fixed): but inside a compound type, by its name", fixedGap $ mlFails (ml
          [ "let span (begun : Number) (ended : Number ∩ Gt begun) : Number = ended"
          , "let out : Document ="
          , "  a = span 1863 1862" ]) ["expectedRefinement = \"Gt Begun\""])
    , ("gap 142 (fixed): inside a compound type too, as the caller's value", mlFails (ml
          [ "let span (begun : Number) (ended : Number ∩ Gt begun) : Number = ended"
          , "let out : Document ="
          , "  a = span 1863 1862" ])
          ["expectedRefinement = \"Gt 1863\"", "stepType = Applied \"gt\" [Is (IsNumber 1863.0)]"])
    , ("gap 141: a refinement failed directly is told its doc as the rule it broke", mlFails (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = 18930 :: Year" ]) ["A year between 1000 and 2100."])
    , ("gap 141 (fixed): but failed inside another refinement, its doc is not told", fixedGap $ mlFailsWithout (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "refinement Work ="
          , "  doc \"A work, with its year.\""
          , "  Record year -> Year"
          , "let out : Document ="
          , "  a = (year = 18930) :: Work" ]) "A year between 1000 and 2100.")
    , ("gap 141 (fixed): nor inside an array's type", fixedGap $ mlFailsWithout (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = [ 1863 | 18930 ] :: Array Year" ]) "A year between 1000 and 2100.")
    , ("every rule a failure crosses is stated, outermost first", mlFails (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "refinement Work ="
          , "  doc \"A work, with its year.\""
          , "  Record year -> Year"
          , "let out : Document ="
          , "  a = (year = 18930) :: Work" ])
          ["Work: A work, with its year.\\nYear: A year between 1000 and 2100."])
    , ("inside an array's type, the element's", mlFails (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = [ 1863 | 18930 ] :: Array Year" ]) ["Year: A year between 1000 and 2100."])
    , ("a refinement given arguments named as applied", mlFails (ml
          [ "import std/array"
          , "refinement Classified (term : Text) ="
          , "  doc \"A record classified as the term.\""
          , "  <r ∈ Record classified_as -> ?terms .. : array/contains terms term>"
          , "refinement Painting ="
          , "  doc \"A work classified as a painting.\""
          , "  Record title -> Text .. ∩ Classified \"painting\""
          , "let out : Document ="
          , "  a = (title = \"Olympia\"; classified_as = [ \"print\" ]) :: Painting" ])
          [ "Painting: A work classified as a painting.\\n"
            <> "Classified \\\"painting\\\": A record classified as the term." ])
    , ("a union outside both states none below it", mlFailsWithout (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = \"x\" :: Year ∪ Number" ]) "A year between")
    , ("nor a branch given up for one that holds", mlCompiles (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = 18930 :: Year ∪ Number" ]) "{\"a\": 18930}")
    , ("gap 136: a body outside its stated result, not a case, passes the analysis", mlCompiles (ml
          [ "let f (x : Number) : Text = x"
          , "let out : Document ="
          , "  r = 1" ]) "{\"r\": 1}")
    , ("gap 102 (fixed): pairs on one line outside ( ) are refused as a line out of its block",
          fixedGap $ refusedWith "line 1, col 15" "This line is at column 15, but the lines of the block above it are at column 9"
                      "let r = a = 1 b = 2")
    , ("gap 103 (fixed): a line at its block's column, offside, is refused in Megaparsec's words",
          fixedGap $ refusedWith "line 2, col 9" "this line is at column 9, not right of 9" (ml [ "let r = [ 1", "        | 2 ]" ]))
    , ("gap 87 (fixed): an export cannot name a refinement as a type", fixedGap $ mlFailsToParse exportsTitled)
    , ("an export names a refinement as a type",  mlCompiles exportsTitled "{\"titled\": true}")
    , ("and the printer writes it so",            printsWith exportsTitled "export Titled\n")
    ]
    where
    year = R.Named (R.RDefined "year")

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

-- An ML program as the printer writes it back, its declarations in the order written
printed :: Text -> Either OuroError Text
printed source = do
    decls <- ML.parseText "p.ouro" source
    pure (T.concat (map (printDecl (refinementsOf decls)) decls))
    where
    refinementsOf :: [ML.ParsedDecl] -> [Text]
    refinementsOf decls = concatMap refinementOf decls

    refinementOf :: ML.ParsedDecl -> [Text]
    refinementOf = \case
        ML.PFunction (SomeFunction (Function RefinementKind _ name _ _ _ _)) -> [name]
        _other                                                              -> []

-- The printer writes the program with the given text in it
printsWith :: Text -> Text -> Property
printsWith source fragment = withTests 1 . property $
    case printed source of
        Right written -> annotate (T.unpack written) >> assert (fragment `T.isInfixOf` written)
        Left err      -> annotateShow err >> failure

mlFailsToParse :: Text -> Property
mlFailsToParse source = withTests 1 . property $
    case compile "gap.ouro" "out" source of
        CompilationFailure _ errs -> annotateShow errs >> assert (any (T.isInfixOf "Syntax" . T.pack . show) errs)
        CompilationSuccess _ ast  -> annotateShow ast >> failure

-- An ML program compiled for its document out, and its JSON; or its errors, or warnings, mentioning each text
mlCompiles :: Text -> Text -> Property
mlCompiles source expected = withTests 1 . property $
    case compile "closed.ouro" "out" source of
        CompilationSuccess _ ast  -> squash (TL.toStrict (toJSON defaultOptions ast)) === squash expected
        CompilationFailure _ errs -> annotateShow errs >> failure

mlFails :: Text -> [Text] -> Property
mlFails source messages = withTests 1 . property $
    case compile "closed.ouro" "out" source of
        CompilationFailure _ errs -> do
                                     annotateShow errs
                                     assert (all (\m -> any (T.isInfixOf m . T.pack . show) errs) messages)
        CompilationSuccess _ ast  -> annotateShow ast >> failure

-- Fails, and no error mentions the text
mlFailsWithout :: Text -> Text -> Property
mlFailsWithout source message = withTests 1 . property $
    case compile "closed.ouro" "out" source of
        CompilationFailure _ errs -> do
                                     annotateShow errs
                                     assert (not (any (T.isInfixOf message . T.pack . show) errs))
        CompilationSuccess _ ast  -> annotateShow ast >> failure

mlWarns, mlWarnsWithout :: Text -> Text -> Property
mlWarns source message = mlWarning source (any (T.isInfixOf message . T.pack . show))
mlWarnsWithout source message = mlWarning source (not . any (T.isInfixOf message . T.pack . show))

mlWarning :: Text -> ([OuroWarning] -> Bool) -> Property
mlWarning source holds = withTests 1 . property $
    case compile "closed.ouro" "out" source of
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
