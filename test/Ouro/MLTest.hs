{-# LANGUAGE OverloadedStrings #-}
module Ouro.MLTest
( twins
, layout
) where

import           Data.Ouro.Lisp.Canon  (canonicalModule)
import qualified Data.Ouro.Lisp.Lexer  as LX
import           Data.Ouro.Lisp.Module.Types (Module)
import qualified Data.Ouro.Lisp.Parser as LP
import qualified Data.Ouro.ML.Parser   as ML
import           Data.Text             (Text)
import qualified Data.Text             as T
import           Hedgehog


-- ML Ouro is the Lisp's meaning in other clothes: each ML program here parses to the very tree
-- its Lisp twin does, once Canon has run on both and their positions are set aside. Names are
-- read into the compiler's spelling, to_string as to-string and Aat-term as aat-term; keys are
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
                                                           "(define/procedure named ⊢ record (<r ⊢ record>) ((inlay r) :language (make array 1)))")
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
    , ("where, its bindings in a let",            sameTree (ml [ "let total ="
                                                               , "    a + b"
                                                               , "    where a = 1"
                                                               , "          b = 2" ])
                                                           "(define/constant total (let ($a 1 $b 2) (+ a b)))")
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
    , ("a refinement as a type alone",            sameBodyless "r" "refinement Titled = Record _label -> Line"
                                                                   "(define/refinement titled <r ⊢ (record <_label ↦ line>)>)")
    , ("a record type's maplets, one a line",     sameBodyless "r" (ml [ "refinement Named ="
                                                                       , "    doc \"A name, in a language.\""
                                                                       , "    Record type     -> \"Name\""
                                                                       , "           content -> Line"
                                                                       , "           ..                 " ])
                                                                   "(define/refinement named <r ⊢ (record <type ↦ \"Name\"> <content ↦ line>)> (doc \"A name, in a language.\"))")
    , ("a type given as an argument",             sameBodyless "s" "refinement Vector (P : Refinement) (n : Natural) = Array P ∩ Size n"
                                                                   "(define/refinement vector <s ⊢ (∩ (array p) (size n))> (<p ⊢ refinement> <n ⊢ natural>))")
    , ("a binder in a record type",               sameTree (ml [ "refinement Aat-term ="
                                                               , "    <t ∈ Record id   -> (?i : Uri)"
                                                               , "                type -> \"Type\""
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

-- An ML program refused at a place, with a message saying what is wrong
refusedWith :: Text -> Text -> Text -> Property
refusedWith place message source = withTests 1 . property $
    case ML.parseModule "layout.ouro" source of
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
    case (canonicalModule <$> ML.parseModule "twin.ouro" mlSource, canonicalModule <$> (LX.tokenize "twin.ouro" lispSource >>= LP.parseModule)) of
        (Right fromML, Right fromLisp) -> fromMLAs (erased fromML) === erased fromLisp
        (Left err, _)                  -> annotate ("ML: " <> show err) >> failure
        (_, Left err)                  -> annotate ("Lisp: " <> show err) >> failure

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
