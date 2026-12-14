{-# LANGUAGE OverloadedStrings #-}
module Ouro.MLTest
( twins
, layout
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
import qualified Data.Ouro.Lisp.Lexer        as LX
import           Data.Ouro.Lisp.Module.Types (Module (..))
import qualified Data.Ouro.Lisp.Parser       as LP
import           Data.Ouro.Error.Types       (OuroError, OuroWarning)
import qualified Data.Text.Lazy              as TL
import           Utils                       (describe, fixedGap, squash)
import           Data.Ouro.ML.Fixity         (builtinFixities, coherent, groupModule)
import qualified Data.Ouro.ML.Parser         as ML
import           Data.Ouro.ML.Printer        (Conversion (..), convertLisp)
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Hedgehog


-- ML Ouro is the Lisp's meaning in other clothes: each ML program here parses to the very tree
-- its Lisp twin does, once Canon has run on both and their positions are set aside. Names are
-- read into the compiler's spelling, to_string as to-string and Aat-Term as aat-term; keys are
-- data, kept as written.
twins :: Group
twins = Group "ML Ouro: each program the tree of its Lisp twin"
    [ ("a procedure, its parameters typed",       sameTree (ml [ "let example (path : Text) : Uri ="
                                                               , "    \"https://linked.art/example/\" ++ path" ])
                                                           "(define/procedure example ⊢ uri (<path ⊢ text>) (++ \"https://linked.art/example/\" path))")
    , ("its doc first, in a block",               sameTree (ml [ "let example (path : Text) : Uri ="
                                                               , "    doc \"Where Linked Art's examples are published.\""
                                                               , "    \"https://linked.art/example/\" ++ path" ])
                                                           "(define/procedure example ⊢ uri (<path ⊢ text>) (doc \"Where Linked Art's examples are published.\") (++ \"https://linked.art/example/\" path))")
    , ("a name's snake_case, the compiler's kebab", sameTree (ml [ "let to_text (n : Number) : Text ="
                                                                 , "    to_string n" ])
                                                             "(define/procedure to-text ⊢ text (<n ⊢ number>) (to-string n))")
    , ("a parameter untyped",                     sameTree "let twice x = x * 2"
                                                           "(define/procedure twice (x) (* x 2))")
    , ("a constant",                              sameTree "let answer = 42"
                                                           "(define/constant answer 42)")
    , ("a record, its lines pairs",               sameTree (ml [ "let object (slug : Text) (label : Text) : Record ="
                                                               , "    id     = \"https://e.org/\" ++ slug"
                                                               , "    type   = \"HumanMadeObject\""
                                                               , "    _label = label" ])
                                                           "(define/procedure object ⊢ record (<slug ⊢ text> <label ⊢ text>) (:id (++ \"https://e.org/\" slug) :type \"HumanMadeObject\" :_label label))")
    , ("include, an inlay, first",                sameTree (ml [ "let named (r : Record) : Record ="
                                                               , "    include r"
                                                               , "    language = [ 1 ]" ])
                                                           "(define/procedure named ⊢ record (<r ⊢ record>) (with r :language (make array 1)))")
    , ("a record on one line, in an expression",  sameTree "let r = f (type = \"Person\" _label = \"Seller\") 2"
                                                           "(define/constant r (f (:type \"Person\" :_label \"Seller\") 2))")
    , ("an include in a record on one line",      sameTree "let r (x : Record) = [ (include x a = 1) ]"
                                                           "(define/procedure r (<x ⊢ record>) (make array (with x :a 1)))")
    , ("a where inside an expression",            sameTree "let n = f (a + b where a = 1 b = 2) 3"
                                                           "(define/constant n (f (let ($a 1 $b 2) (+ a b)) 3))")
    , ("an assertion's type ends at the next key", sameTree "let r = [ (id = \"u\" :: Uri type = \"Type\") ]"
                                                           "(define/constant r (make array (:id <\"u\" ⊢ uri> :type \"Type\")))")
    , ("maplets on one line, in a parameter",     sameTree "let f (r : Record a -> Text b -> (?n : Number) ..) = r"
                                                           "(define/procedure f (<r ⊢ (record <a ↦ text> <b ↦ <?n ⊢ number>>)>) r)")
    , ("a record nested below its key",           sameTree (ml [ "let made : Record ="
                                                               , "    produced_by ="
                                                               , "        type     = \"Production\""
                                                               , "        timespan ="
                                                               , "            begin = 1503" ])
                                                           "(define/constant made ⊢ record (:produced_by (:type \"Production\" :timespan (:begin 1503))))")
    , ("an array, | between elements",           sameTree "let xs = [ 1 | 2 | 3 ]"
                                                           "(define/constant xs (make array 1 2 3))")
    , ("--- between elements down the page",      sameTree (ml [ "let xs ="
                                                               , "    [ f 1"
                                                               , "      ---"
                                                               , "      f 2 ]" ])
                                                           "(define/constant xs (make array (f 1) (f 2)))")
    , ("pairs in brackets, a record each",        sameTree (ml [ "let sets ="
                                                               , "    [ type   = \"Set\""
                                                               , "      _label = \"A\""
                                                               , "      ---"
                                                               , "      type   = \"Set\" ]" ])
                                                           "(define/constant sets (make array (:type \"Set\" :_label \"A\") (:type \"Set\")))")
    , ("the empty array",                         sameTree "let none = [ ]"
                                                           "(define/constant none (make array))")
    , ("a call going on below, deeper",           sameTree (ml [ "let paid ="
                                                               , "    payment (money 8.8 pounds)"
                                                               , "            adams simpson" ])
                                                           "(define/constant paid (payment (money 8.8 pounds) adams simpson))")
    , ("arithmetic, by precedence",               sameTree "let n = 1 + 2 * 3 - 4"
                                                           "(define/constant n (- (+ 1 (* 2 3)) 4))")
    , ("++ looser than +",                        sameTree "let t = \"a\" ++ to_string (1 + 2)"
                                                           "(define/constant t (++ \"a\" (to-string (+ 1 2))))")
    , ("comparisons, and, or",                    sameTree "let ok (x : Number) : Boolean = x == 1 or x < 2 and not true"
                                                           "(define/procedure ok ⊢ boolean (<x ⊢ number>) (or <x eq 1> (and <x lt 2> (not true))))")
    , ("∈ asks, :: asserts",                      sameTree "let b = 1 ∈ Number and (\"u\" :: Uri) == \"u\""
                                                           "(define/constant b (and <1 ∈ number> <<\"u\" ⊢ uri> eq \"u\">))")
    , ("in is ∈",                                 sameTree "let b = 1 in Number"
                                                           "(define/constant b <1 ∈ number>)")
    , ("a type applied and met",                  sameTree "let f (xs : Array Text ∩ Array Line) = xs"
                                                           "(define/procedure f (<xs ⊢ (∩ (array text) (array line))>) xs)")
    , ("a lambda",                                sameTree "let add = fn a b => a + b"
                                                           "(define/constant add (fn (a b) (+ a b)))")
    , ("with, its pairs in one",                  sameTree "let r (x : Record) = x with a = 1 with b = 2"
                                                           "(define/procedure r (<x ⊢ record>) (with x :a 1 :b 2))")
    , ("|> threads, a with among its steps",      sameTree "let t (x : Number) = x |> to_string |> pad_start 4 \"0\" with a = 1"
                                                           "(define/procedure t (<x ⊢ number>) (-> x (to-string) (pad-start 4 \"0\") (with :a 1)))")
    , ("a case, its branches below",              sameTree (ml [ "let first (xs : Array Text) : Text ="
                                                               , "    xs"
                                                               , "        | [?head | ?..rest] = head"
                                                               , "        | otherwise         = \"\"" ])
                                                           "(define/procedure first ⊢ text (<xs ⊢ (array text)>) (case xs ((?head ?..rest) head) (otherwise \"\")))")
    , ("a case head a type, asked",               sameTree (ml [ "let kind (x : Value) : Text ="
                                                               , "    x"
                                                               , "        | Text      = \"text\""
                                                               , "        | otherwise = \"other\"" ])
                                                           "(define/procedure kind ⊢ text (<x ⊢ value>) (case x (text \"text\") (otherwise \"other\")))")
    , ("a case in parentheses, asserted",         sameTree "let name (x : Number) = (x | 1 = \"one\" | otherwise = \"other\") :: Line"
                                                           "(define/procedure name (<x ⊢ number>) <(case x (1 \"one\") (otherwise \"other\")) ⊢ line>)")
    , ("its branches on lines of their own",      sameTree (ml [ "let name (x : Number) ="
                                                               , "    (x | 1 = \"one\""
                                                               , "       | 2 = \"two\""
                                                               , "       | otherwise = \"other\") :: Line" ])
                                                           "(define/procedure name (<x ⊢ number>) <(case x (1 \"one\") (2 \"two\") (otherwise \"other\")) ⊢ line>)")
    , ("where, its bindings in a let",            sameTree (ml [ "let total ="
                                                               , "    a + b"
                                                               , "    where a = 1"
                                                               , "          b = 2" ])
                                                           "(define/constant total (let ($a 1 $b 2) (+ a b)))")
    , ("|> at its subject's column, F#'s exception", sameTree (ml [ "let f (xs : Array Number) : Array Number ="
                                                               , "    xs"
                                                               , "    |> array/union [ 1 ]"
                                                               , "    |> array/setminus [ 2 ]" ])
                                                           "(define/procedure f ⊢ (array number) (<xs ⊢ (array number)>) (-> xs (array/union (make array 1)) (array/setminus (make array 2))))")
    , ("and an operator, a line's first",         sameTree (ml [ "let t (a : Text) : Text ="
                                                               , "    a"
                                                               , "    ++ \"!\"" ])
                                                           "(define/procedure t ⊢ text (<a ⊢ text>) (++ a \"!\"))")
    , ("a record's next key still a pair",        sameTree (ml [ "let r ="
                                                               , "    a = 1"
                                                               , "    b = 2" ])
                                                           "(define/constant r (:a 1 :b 2))")
    , ("one begun with an operator's character too", sameTree (ml [ "let r ="
                                                               , "    a      = \"x\""
                                                               , "    @graph = 2" ])
                                                           "(define/constant r (:a \"x\" :@graph 2))")
    , ("a range, Haskell's",                      sameTree "let r (n : Number) : Array = [1 .. n]"
                                                           "(define/procedure r ⊢ array (<n ⊢ number>) (1..n))")
    , ("its ends any expressions, unspaced too",  sameTree "let r (n : Number) : Array = [2..n + 1]"
                                                           "(define/procedure r ⊢ array (<n ⊢ number>) (2..(+ n 1)))")
    , ("F*'s layout: the type, then = and the body", sameTree (ml [ "let search (sought : Text) (found : Array)"
                                                               , "  : Record"
                                                               , "  = type   = \"Activity\""
                                                               , "    _label = \"Search for \" ++ sought"
                                                               , "    found  = found" ])
                                                           "(define/procedure search ⊢ record (<sought ⊢ text> <found ⊢ array>) (:type \"Activity\" :_label (++ \"Search for \" sought) :found found))")
    , ("and an expression after the =",           sameTree (ml [ "let twice (n : Number)"
                                                               , "  : Number"
                                                               , "  = n * 2" ])
                                                           "(define/procedure twice ⊢ number (<n ⊢ number>) (* n 2))")
    , ("a result's type runs to the body's =",    sameTree "let same (xs : Array a) : Array a = xs"
                                                           "(define/procedure same ⊢ (array a) (<xs ⊢ (array a)>) xs)")
    , ("a where at a record's column, over the record", sameTree (ml [ "let r ="
                                                               , "    a = b"
                                                               , "    c = b + 1"
                                                               , "    where b = 1" ])
                                                           "(define/constant r (let ($b 1) (:a b :c (+ b 1))))")
    , ("one right of the last pair, its value's",  sameTree (ml [ "let r ="
                                                               , "    a = 1"
                                                               , "    c = b + 1"
                                                               , "        where b = 1" ])
                                                           "(define/constant r (:a 1 :c (let ($b 1) (+ b 1))))")
    , ("prose, folded as the Lisp's",             sameTree (ml [ "let t ="
                                                               , "    prose | one line"
                                                               , "          | and the next" ])
                                                           (lisp [ "(define/constant t (prose | one line"
                                                                 , "                      | and the next"
                                                                 , "  ))" ]))
    , ("a constant of type Document, a document", sameTree (ml [ "let g : Document ="
                                                               , "    a = 1" ])
                                                           "(document g (:a 1))")
    , ("a block argument, a record below a name", sameTree (ml [ "let g : Document ="
                                                               , "    wrapped"
                                                               , "        a = 1"
                                                               , "        b = 2" ])
                                                           "(document g (wrapped (:a 1 :b 2)))")
    , ("imports and exports, names translated",   sameTree (ml [ "import linked_art/base"
                                                               , "export join_with"
                                                               , "       text/upper_case"
                                                               , "let join_with (xs : Array Text) = xs" ])
                                                           "(import linked-art/base) (export join-with text/upper-case) (define/procedure join-with (<xs ⊢ (array text)>) xs)")
    , ("comments are nothing",                    sameTree (ml [ "(* a comment *)"
                                                               , "let n = 1 (* and (* nested *) one *)" ])
                                                           "(define/constant n 1)")

    -- Refinements: a set-builder names its subject; a type alone names none, compared here
    -- under its Lisp twin's name
    , ("a refinement as a set-builder",           sameTree "refinement Big = <n ∈ Number : n > 3>"
                                                           "(define/refinement big <n ⊢ number> (gt n 3))")
    , ("its arguments after its subject",         sameTree "refinement Sized (n : Natural) = <xs ∈ Array : xs ∈ Size n>"
                                                           "(define/refinement sized <xs ⊢ array> (<n ⊢ natural>) <xs ∈ (size n)>)")
    , ("a refinement as a type alone",            sameBodyless "r" "refinement Titled = Record _label -> Line .."
                                                                   "(define/refinement titled <r ⊢ (record <_label ↦ line>)>)")
    , ("a record type's maplets, one a line",     sameBodyless "r" (ml [ "refinement Named ="
                                                                       , "    doc \"A name, in a language.\""
                                                                       , "    Record type     -> \"Name\""
                                                                       , "           content -> Line"
                                                                       , "           ..                 " ])
                                                                   "(define/refinement named <r ⊢ (record <type ↦ \"Name\"> <content ↦ line>)> (doc \"A name, in a language.\"))")
    , ("a type given as an argument",             sameBodyless "s" "refinement Vector (p : Refinement) (n : Natural) = Array p ∩ Size n"
                                                                   "(define/refinement vector <s ⊢ (∩ (array p) (size n))> (<p ⊢ refinement> <n ⊢ natural>))")
    , ("a binder in a record type",               sameTree (ml [ "refinement Aat-Term ="
                                                               , "    <t ∈ Record id   -> (?i : Uri)"
                                                               , "                type -> \"Type\" .."
                                                               , "       : text/starts_with i \"http://vocab.getty.edu/aat/\">" ])
                                                           "(define/refinement aat-term <t ⊢ (record <id ↦ <?i ⊢ uri>> <type ↦ \"Type\">)> (text/starts-with i \"http://vocab.getty.edu/aat/\"))")
    , ("a relation met with a refinement",        sameTree "let f (x : Titled ∩ Gt 3) = x"
                                                           "(define/procedure f (<x ⊢ (∩ titled (gt 3))>) x)")
    ]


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
    , ("the last moved out, a sibling, silently", sameTree (production "            took_place_at  = 1" "        carried_out_by = 2")
                                                           "(document o (wrapped (:produced_by (:type \"Production\" :took_place_at 1) :carried_out_by 2)))")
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
    [ ("a run of literals is elements",           sameTree "let xs = [ 1 2 3 4 ]"
                                                           "(define/constant xs (make array 1 2 3 4))")
    , ("texts too, beside a bar",                 sameTree "let xs (x : Text) = [ \"en\" \"fr\" | x ]"
                                                           "(define/procedure xs (<x ⊢ text>) (make array \"en\" \"fr\" x))")
    , ("a call in an array, no parentheses",      sameTree "let xs = [ f 1 2 | g 3 ]"
                                                           "(define/constant xs (make array (f 1 2) (g 3)))")
    , ("operators across orders, grouped",        sameTree "let b (x : Number) (y : Text) = x + 1 * 2 == 3 and y ++ \"a\" != \"b\""
                                                           "(define/procedure b (<x ⊢ number> <y ⊢ text>) (and <(+ x (* 1 2)) eq 3> <(++ y \"a\") neq \"b\">))")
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
    , ("keywords as keys",                        sameTree (ml [ "let r : Record ="
                                                               , "    where   = \"Amsterdam\""
                                                               , "    doc     = 1"
                                                               , "    include = 2" ])
                                                           "(define/constant r ⊢ record (:where \"Amsterdam\" :doc 1 :include 2))")
    , ("a keyword as a key on one line",          sameTree "let r = f (where = 1 with = 2)"
                                                           "(define/constant r (f (:where 1 :with 2)))")

    -- empty, its kind written beside it
    , ("empty, a definition's type its kind",     sameTree "let r : Record = empty"
                                                           "(define/constant r ⊢ record (make record))")
    , ("empty :: Array, the empty array",         sameTree "let r = (xs = empty :: Array)"
                                                           "(define/constant r (:xs (make array)))")
    , ("empty :: Record, the empty record",       sameTree "let r = [ empty :: Record ]"
                                                           "(define/constant r (make array (make record)))")
    , ("empty under a record type, asserted",     sameTree "let r = empty :: Record a -> Text .."
                                                           "(define/constant r <(make record) ⊢ (record <a ↦ text>)>)")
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
    , ("closed, a key it does not list refused",  mlFails (taking "Record a -> Number" "(a = 1 b = 2)") ["stepPart = Extra \"b\""])
    , ("and the type written without ..",         mlFails (taking "Record a -> Number" "(a = 1 b = 2)") ["expectedRefinement = \"Record a -> Number\""])
    , ("open with .., a key more allowed",        mlCompiles (taking "Record a -> Number .." "(a = 1 b = 2)") "{\"out\": {\"a\": 1, \"b\": 2}}")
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
    , ("gap 85: in a set-builder, x ∈ Has k and x ∈ ( … ) is refused", mlFailsToParse (ml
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
    , ("gap 94: a where after a nested record's own is refused", mlFailsToParse (ml
          [ "let out : Document ="
          , "  y     = x"
          , "  inner ="
          , "    z = x"
          , "    where x = \"inner\""
          , "  where x = \"outer\"" ]))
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
          , "  r = (a = 1 @id = 2)" ]))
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
    , ("gap 105: a document of several lines is refused with a hint in the Lisp's syntax", mlFails (ml
          [ "let f r = r"
          , "let out : Document ="
          , "  f"
          , "  a = 1" ]) ["(document out (:key value ...))"])
    , ("gap 105: and date + duration is warned of as the Lisp's (+ date duration)", mlWarns (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) + days 2" ]) "(+ date duration)")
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
    , ("inline too, and as a maplet's key",       sameTree "let f (r : Record sitter-null -> Boolean ..) = (sitter-null = true)"
                                                           "(define/procedure f (<r ⊢ (record <sitter-null ↦ boolean>)>) (:sitter-null true))")
    , ("a value's name still subtracts",          sameTree "let f (x : Number) = x-1"
                                                           "(define/procedure f (<x ⊢ number>) (- x 1))")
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
    [ ("a type's name, every part capitalised",   sameBodyless "x" "refinement Non-Empty-Text = Text" "(define/refinement non-empty-text <x ⊢ text>)")
    , ("a part lowercase is refused",             refusedWith "line 1, col 12" "'Non-empty' is no type's name: a type's name is Big-Kebab-Case, every part capitalised, 'Non-Empty'"
                                                              "refinement Non-empty = Text")
    , ("in a type as well",                       refusedWith "line 1, col 12" "'Aat-term'" "let f (x : Aat-term) = x")
    , ("a variable alone a whole type",           sameTree "let f (xs : Array (Number ∩ α)) : α = xs"
                                                           "(define/procedure f ⊢ α (<xs ⊢ (array (∩ number α))>) xs)")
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
    , ("an operator as a value, in ( )",           sameTree "let n (xs : Array Number) = fold xs 0 (+)"
                                                            "(define/procedure n (<xs ⊢ (array number)>) (fold xs 0 +))")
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


-- An ML program and a Lisp program, parsed, made canonical, and compared without positions
sameTree :: Text -> Text -> Property
sameTree = sameTreeAs id

-- The same, for a refinement that is a type alone: its subject, which the ML names %subject,
-- compared under the name its Lisp twin gives it
sameBodyless :: Text -> Text -> Text -> Property
sameBodyless subject = sameTreeAs (T.replace "\"%subject\"" ("\"" <> subject <> "\""))

sameTreeAs :: (Text -> Text) -> Text -> Text -> Property
sameTreeAs fromMLAs mlSource lispSource = withTests 1 . property $
    case (canonicalModule <$> readML "twin.ouro" mlSource, canonicalModule <$> (LX.tokenize "twin.ouro" lispSource >>= LP.parseModule)) of
        (Right fromML, Right fromLisp) -> fromMLAs (erased fromML) === erased fromLisp
        (Left err, _)                  -> annotate ("ML: " <> show err) >> failure
        (_, Left err)                  -> annotate ("Lisp: " <> show err) >> failure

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

ml, lisp :: [Text] -> Text
ml   = T.unlines
lisp = T.unlines
