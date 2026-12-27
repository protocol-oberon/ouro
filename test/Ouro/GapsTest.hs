{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedStrings #-}

-- The known gaps, numbered as the spec's Known gaps cites them. An open gap is pinned as it behaves
-- today. A fixed gap keeps a test of the right behaviour, "gap N (fixed)", beside its old pin,
-- "gap N (was)", run negated (fixedGap), so the old behaviour coming back fails the suite.
module Ouro.GapsTest
( openGaps
, fixedGaps
) where

import qualified Data.Text                         as T
import qualified Data.Text.IO                      as TIO
import qualified Data.Text.Lazy                    as TL
import           Hedgehog
import           Language.Ouroboros                (LinterWarning (..), SemanticWarning (..), VocabularyWarning (..),
                                                    WarningContext (..), defaultOptions, smartWarningCode, validate)
import qualified Language.Ouroboros.Internal.Types as R
import           Utils                             (compilesToJSON, compilesWithoutWarnings, emitsExactly, failsWith,
                                                    failsWithout, fixedGap, importsFailAt, importsFailTimes, importsFailWith,
                                                    importsToJSON, ml, mlCompiles,
                                                    mlFails, mlFailsToParse, mlFailsWithout, mlWarns, printsWith, refusedWith,
                                                    warnsWith)


-- Open gaps, and those kept as they are, each as it behaves today, newest first
openGaps :: Group
openGaps = Group "Known gaps: open, as they behave today"
    [ ("gap 165: the library's public modules take a LoadEnv they do not export", withTests 1 . property $ do
          let exports = T.takeWhile (/= ')') . snd . T.breakOn "\n( "
          library <- evalIO (TIO.readFile "src/Language/Ouroboros.hs")
          build   <- evalIO (TIO.readFile "src/Language/Ouroboros/Build.hs")
          assert ("compileUsing :: forall m. Monad m => LoadEnv m" `T.isInfixOf` library)
          assert ("buildModules :: Monad m => LoadEnv m" `T.isInfixOf` build)
          assert (not (any ("LoadEnv" `T.isInfixOf`) (map exports [library, build]))))
    , ("gap 153: validate reads a null and writes it back", withTests 1 . property $
                                                    fmap (T.isInfixOf "\"a\": null" . TL.toStrict)
                                                         (validate "t.json" "{\"a\": null}" defaultOptions)
                                                    === Right True)
    , ("gap 152: a document's value may be a number", mlCompiles "let out : Document = 1" "1")
    , ("gap 152: or a text",                       mlCompiles "let out : Document = \"Olympia\"" "\"Olympia\"")
    , ("gap 152: and Document is no refinement to ask", mlFails (ml
          [ "let out : Document ="
          , "  r = (a = 1) ∈ Document" ]) ["Unknown refinement"])
    , ("gap 151: an infinite number is in Data when asked", mlCompiles (ml
          [ "let out : Document ="
          , "  r = (1e308 * 10) ∈ Data" ]) "{\"r\": true}")
    , ("gap 151: but refused as no finite number in a document", mlFails (ml
          [ "let out : Document ="
          , "  r = 1e308 * 10" ]) ["a finite Number"])
    , ("gap 150: a key an include holds, written again after it, moves to the end", mlCompiles (ml
          [ "let base = (a = 1; b = 2; c = 3)"
          , "let out : Document ="
          , "  r ="
          , "    include base"
          , "    b = 20" ]) "{\"r\": {\"a\": 1, \"c\": 3, \"b\": 20}}")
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
    , ("gap 140: a fraction where a natural is required is told what an integer is, -1 among them", mlFails (ml
          [ "let out : Document ="
          , "  a = 1.5 :: Natural" ]) ["a number with a fraction", "An integer is a whole number, finite: -1, 0, 42"])
    , ("gap 137: a keyword bound by a where is refused as expecting a '/', not named a keyword",
          refusedWith "line 3, col 12" "expecting '/'" (ml [ "let out : Document =", "  r = x", "  where and = 1; x = 2" ]))
    , ("gap 137: and a keyword as a parameter as an unexpected 'f'",
          refusedWith "line 1, col 8" "unexpected 'f'" (ml [ "let f (fn : Number) : Number = fn", "let out : Document =", "  r = f 1" ]))
    , ("gap 136: a body outside its stated result, not a case, passes the analysis", mlCompiles (ml
          [ "let f (x : Number) : Text = x"
          , "let out : Document ="
          , "  r = 1" ]) "{\"r\": 1}")
    , ("gap 135: a refinement and a procedure differing only in case are one name defined twice", mlFails (ml
          [ "refinement Produced = Record produced_by -> (Record ..) .."
          , "let produced (o : Record produced_by -> (?p : a) ..) : a = p"
          , "let out : Document ="
          , "  r = 1" ]) ["defined more than once"])
    , ("gap 134: a refusal writes a type variable a as A", mlFails (ml
          [ "let ts (p : Record timespan -> (?t : a) ..) : a = t"
          , "let out : Document ="
          , "  r = ts (label = 1)" ]) ["expectedRefinement = \"Record timespan -> (?t : A) ..\""])
    , ("gap 129: a constant nothing uses holds an error, unreported", mlCompiles (ml
          [ "let unused = 1 :: Text"
          , "let out : Document ="
          , "  r = 1" ]) "{\"r\": 1}")
    , ("but a where's binding nothing uses is reported", mlFails (ml
          [ "let out : Document ="
          , "  r = 1"
          , "  where unused = 1 :: Text" ]) ["expectedRefinement = \"Text\""])
    , ("gap 128: a closed record type's last key takes a ∪ after it, so the second record is no branch", mlCompiles (ml
          [ "refinement Two ="
          , "  Record leaf -> Number ∪ Record other -> Text"
          , "let out : Document ="
          , "  a = (other = \"x\") ∈ Two"
          , "  b = (leaf = (other = \"x\")) ∈ Two" ]) "{\"a\": false, \"b\": true}")
    , ("gap 128: in ( ), each record is a branch", mlCompiles (ml
          [ "refinement Two ="
          , "  (Record leaf -> Number) ∪ (Record other -> Text)"
          , "let out : Document ="
          , "  a = (other = \"x\") ∈ Two" ]) "{\"a\": true}")
    , ("gap 127: a module path's empty part is refused as an unexpected '/', the empty part unnamed",
          refusedWith "line 1, col 9" "unexpected '/'" (ml [ "import a//b", "let out : Document =", "  r = 1" ]))
    , ("gap 126: an import with no module is refused as a line out of its column",
          refusedWith "line 2, col 1" "This line is at column 1" (ml [ "import", "let out : Document =", "  r = 1" ]))
    , ("gap 126: and one with as and no name",
          refusedWith "line 2, col 1" "This line is at column 1" (ml [ "import linked_art/base as", "let out : Document =", "  r = 1" ]))
    , ("gap 125: an empty export is refused as an unknown parse error",
          refusedWith "line 2, col 1" "unknown parse error" (ml [ "export", "let out : Document =", "  r = 1" ]))
    , ("gap 125: as is a let with no value",
          refusedWith "line 2, col 1" "unknown parse error" (ml [ "let f =", "let out : Document =", "  r = 1" ]))
    , ("gap 124: an import's name may hold a '/'",
          mlCompiles (ml [ "import linked_art/base as a/b", "let out : Document =", "  r = 1" ]) "{\"r\": 1}")
    , ("gap 123: a guard takes a number bare but not a truth value, When false refused",
          refusedWith "line 2, col 16" "unexpected 'f'" (ml [ "let out : Document =", "  r = 1 | When false = \"a\"", "        | otherwise = \"c\"" ]))
    , ("gap 122: a range in steps, the Lisp's (2 4 .. 10), has no ML spelling", mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = [2 | 4 .. 10]" ]))
    , ("gap 121: a text never closed runs to the input's end, reported there, not at its opening quote",
          refusedWith "line 4, col 1" "unexpected end of input" (ml [ "let out : Document =", "  r = \"open", "  s = 1" ]))
    , ("gap 120: a record of includes alone is read as an array, and a record included refused", mlFails (ml
          [ "let out : Document ="
          , "  r = (include (a = 1); include (b = 2))" ]) ["a valid Array (or Function resolving to an Array) to inlay"])
    , ("gap 119: a chained ∖ is refused as an unexpected sign, its rule unsaid",
          refusedWith "line 1, col 25" "unexpected '\\8726'" "let f (x : Value ∖ Text ∖ Number) = x")
    , ("gap 118: a record type naming a key twice is refused as no type, at its first column, the key unnamed",
          refusedWith "line 1, col 12" "This is not a type." "let f (r : Record k -> Text; k -> Number) = r")
    , ("gap 116: parts read by a case's value, an argument, are not seen to go down", mlFails (ml
          [ "refinement Labelled ="
          , "  doc \"d\""
          , "  <r ∈ Record : forall (r | Record part -> ?ps .. = ps | otherwise = [ ]) (fn p => p ∈ Labelled)>"
          , "let out : Document ="
          , "  a = (part = [ ]) ∈ Labelled" ]) ["might never finish"])
    , ("gap 104: a type naming the caller's refinement, given to another module's function, is not found there", mlFails (ml
          [ "refinement Big = Gt 10"
          , "let out : Document ="
          , "  r = filter [ 50 | \"a\" ] (asks (Big ∪ Text))" ]) ["No refinement of this module, and no built-in refinement, is named 'Big'"])
    , ("gap 93: a number has no minus, -1",        mlFailsToParse "let g : Document =\n  a = -1\n")
    , ("gap 88: a parameter typed by the type of its own name, (root : Root), is refused", mlFails (ml
          [ "refinement Root = Record id -> Text .."
          , "let f (root : Root) : Text = \"a root\""
          , "let out : Document ="
          , "  one = f (id = \"x\")" ]) ["names it"])
    , ("gap 79: a key named as a value's name is translated, and names no key", mlCompiles (ml
          [ "let r = (part = [ (classified_as = [ 1 ]) | (classified_as = [ 2 ]) ])"
          , "let out : Document ="
          , "    direct = image r part classified_as"
          , "    asked  = r ∈ Has part" ]) "{\"direct\": [], \"asked\": true}")
    , ("gap 79: so has's key, a reserved word, is refused as a name", mlFails (ml
          [ "let out : Document ="
          , "    r = has (the = 1) the" ]) ["'the' is reserved"])
    , ("gap 79 (was): so Has names a key no record has", fixedGap $ mlCompiles (ml
          [ "let r = (classified_as = 1)"
          , "let out : Document ="
          , "    asked = r ∈ Has classified_as" ]) "{\"asked\": false}")
    , ("gap 78: a value named in a relation's argument is written as a type's name", failsWith "emptyWritten = \"Gt Limit \\8745 Text\""
                                                                   "let limit = 3\nlet f (x : Gt Limit ∩ Text) =\n  doc \"d\"\n  x\nlet g : Document =\n  a = 1\n")
    , ("gap 51: decimal arithmetic is binary floating point", compilesToJSON "let g : Document =\n  a = 0.1 + 0.2\n  b = 3 * 1.1\n  c = fold [ 3.72 | 3.36 | 3.4 ] 0 (+)\n"
                                                                   "{\"a\": 0.30000000000000004, \"b\": 3.3000000000000003, \"c\": 10.48}")
    , ("gap 31: a key cannot hold a '.'",            importsFailAt "SYN0000" ("inline-test", 2, 5) ["unexpected ':'"] []
                                                                     "let g : Document =\n  ex:a.b = 1\n  y = 2\n")
    , ("gap 31: nor a '/'",                          importsFailAt "SYN0000" ("inline-test", 2, 5) ["unexpected ':'"] []
                                                                     "let g : Document =\n  ex:a/b = 1\n  y = 2\n")
    , ("gap 31: a '#' ends a key",                   compilesToJSON
                                                                     "let g : Document =\n  ex:a = 1 :: B\n  y    = 2\n"
                                                                     "{\"ex:a\": 1, \"y\": 2}")
    , ("gap 26: an unknown export is a lexical error", importsFailAt "SYN0000" ("inline-test", 1, 8) ["The module exports 'f', but defines no function by that name"] []
                                                                    "export f\nlet g : Document =\n  r = 1\n")
    , ("gap 25: warning codes collide across categories", withTests 1 . property $
                                                    map smartWarningCode [ Lint (UnanchoredLiteral "a" "b")
                                                                         , Semantic (ElidedPropertyAssign "k" "define")
                                                                         , Vocab (UnboundTypeReference "T" "r") ]
                                                    === ["WRN0000", "WRN0000", "WRN0000"])
    ]

-- Fixed gaps, newest first: the behaviour each is now, and the pin of what it was, negated
fixedGaps :: Group
fixedGaps = Group "Known gaps: fixed, as they behave now and no longer"
    [ ("gap 171 (fixed): when refused points to a case on the condition, as its warning does", mlFails (ml
          [ "let out : Document ="
          , "  r = when true 1" ]) ["cond | true = result | otherwise"])
    , ("gap 171 (fixed): and the case it points to compiles", mlCompiles (ml
          [ "let out : Document ="
          , "  r = true"
          , "    | true = 1"
          , "    | otherwise = 0" ]) "{\"r\": 1}")
    , ("gap 171 (was): when refused points to When heading a branch, itself deprecated", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = when true 1" ]) ["x | When (cond) = result"])
    , ("gap 154 (fixed): with of an array is refused naming the forms that take a record", mlFails (ml
          [ "let out : Document ="
          , "  r = [ 1 | 2 ] with k = 3" ]) ["a record, which with and include take"])
    , ("gap 154 (fixed): and so is an include of one", mlFails (ml
          [ "let xs = [ 1 | 2 ]"
          , "let out : Document ="
          , "  r ="
          , "    include xs"
          , "    k = 3" ]) ["a record, which with and include take"])
    , ("gap 154 (was): with of an array is refused in the Lisp's word, inlay", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = [ 1 | 2 ] with k = 3" ]) ["a valid Record to inlay into the current Record scope"])
    , ("gap 154 (was): and so is an include of one", fixedGap $ mlFails (ml
          [ "let xs = [ 1 | 2 ]"
          , "let out : Document ="
          , "  r ="
          , "    include xs"
          , "    k = 3" ]) ["inlay"])
    , ("gap 168 (fixed): a function written in place and given arguments is refused where it is written", mlFails (ml
          [ "let out : Document ="
          , "  r = (fn x => x + 1) 2" ]) ["A function written in place is never applied"])
    , ("gap 168 (fixed): named, or given its argument with |>, it is called", mlCompiles (ml
          [ "let out : Document ="
          , "  r = add_one 2 where add_one = fn x => x + 1"
          , "  s = 2 |> (fn x => x + 1)"
          , "  t = (+) 1 2" ]) "{\"r\": 3, \"s\": 3, \"t\": 3}")
    , ("gap 168 (was): a function written in place and given an argument is the function, the argument dropped", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = (fn x => x + 1) 2" ]) ["TypeMismatch", "a procedure"])
    , ("gap 167 (fixed): a text built-in's hint names its operand a text, and the call as it is reached", mlFails (ml
          [ "import std/text"
          , "let out : Document ="
          , "  r = text/split \"a, b\"" ]) ["text/split takes a text, then the separator: text/split"])
    , ("gap 167 (fixed): a built-in out of bounds is named as ML writes it, replace_at", mlFails (ml
          [ "let out : Document ="
          , "  r = replace_at [ 1 | 2 ] 5 9" ]) ["replace_at"])
    , ("gap 167 (fixed): all given a function is told it is written all bs", mlFails (ml
          [ "let out : Document ="
          , "  r = all [ 1 | 2 ] (fn x => x > 0)" ]) ["all is written all bs"])
    , ("gap 167 (fixed): a type mismatch gives a text as a Text", mlFails (ml
          [ "let out : Document ="
          , "  r = omits (a = 1) \"b\"" ]) ["a Text"])
    , ("gap 167 (was): a text built-in's hint names its operand a String, and the call unqualified", fixedGap $ mlFails (ml
          [ "import std/text"
          , "let out : Document ="
          , "  r = text/split \"a, b\"" ]) ["split takes a String, then the separator: split"])
    , ("gap 167 (was): a built-in out of bounds is named in the Lisp's spelling, replace-at", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = replace_at [ 1 | 2 ] 5 9" ]) ["replace-at"])
    , ("gap 167 (was): all given a function is told it is written (all array)", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = all [ 1 | 2 ] (fn x => x > 0)" ]) ["all is written (all array)"])
    , ("gap 167 (was): a type mismatch gives a text as a String", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = omits (a = 1) \"b\"" ]) ["a String"])
    , ("gap 169 (fixed): an imported refinement may be given arguments", importsToJSON [vectors]
          "import vector\nlet rgb (c : vector/Vector Number 3) = c\nlet g : Document =\n  r = rgb [ 1 2 3 ]\n  s = [ 1 2 ] ∈ vector/Vector Number 3\n  y = 1863 ∈ vector/Year\n"
          "{\"r\": [1, 2, 3], \"s\": false, \"y\": true}")
    , ("gap 169 (fixed): outside it, the refinement's doc is the rule", importsFailWith ["An array of exactly n elements, each in P."] [vectors]
          "import vector\nlet rgb (c : vector/Vector Number 3) = c\nlet g : Document =\n  r = rgb [ 1 2 ]\n")
    , ("gap 169 (was): an imported refinement given arguments is refused as unknown", fixedGap $ importsFailWith ["Unknown refinement: vector/Vector"] [vectors]
          "import vector\nlet rgb (c : vector/Vector Number 3) = c\nlet g : Document =\n  r = rgb [ 1 2 3 ]\n")
    , ("gap 156 (fixed): a relation's argument computed in ( ) may hold an assertion", mlCompiles (ml
          [ "let out : Document ="
          , "  a = (\"1863-01-01T00:00:00Z\" :: Date) ∈ date/Before (\"1900-01-01T00:00:00Z\" :: Date)"
          , "  b = 5 ∈ Gt (3 :: Number)" ]) "{\"a\": true, \"b\": true}")
    , ("gap 156 (fixed): and so may a parameter's type", mlCompiles (ml
          [ "let f (x : Gt (3 :: Number)) = x"
          , "let out : Document ="
          , "  a = f 5" ]) "{\"a\": 5}")
    , ("gap 156 (fixed): an assertion that fails there is a type error, asked or asserted", mlFails (ml
          [ "let out : Document ="
          , "  a = 5 ∈ Gt (\"x\" :: Number)" ]) ["expectedRefinement = \"Number\""])
    , ("gap 156 (was): a relation's argument computed in ( ) holding an assertion is refused", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  a = (\"1863-01-01T00:00:00Z\" :: Date) ∈ date/Before (\"1900-01-01T00:00:00Z\" :: Date)" ]))
    , ("gap 155 (fixed): a where's binding may not shadow a name of the where around it", mlFails (ml
          [ "let out : Document ="
          , "  r = a + b"
          , "  where a = b"
          , "          where b = 1"
          , "        b = 2" ]) ["'b' is bound by the where around it too."])
    , ("a where inside a where's binding is read, scoping over that binding", mlCompiles (ml
          [ "let out : Document ="
          , "  r = a"
          , "  where a = b"
          , "          where b = 1" ]) "{\"r\": 1}")
    , ("gap 155 (was): a where's binding shadows a name of the where around it", fixedGap $ mlCompiles (ml
          [ "let out : Document ="
          , "  r = a + b"
          , "  where a = b"
          , "          where b = 1"
          , "        b = 2" ]) "{\"r\": 3}")
    , ("gap 146 (was): null is an ordinary name, defined and read as any other", fixedGap $ mlCompiles (ml
          [ "let null = 1"
          , "let out : Document ="
          , "  a = null" ]) "{\"a\": 1}")
    , ("gap 146 (fixed): null is no value, refused where it is written", refusedWith "line 2, col 7" "null is no value in Ouro" (ml
          [ "let out : Document ="
          , "  a = null" ]))
    , ("gap 146 (fixed): and no name", refusedWith "line 1, col 5" "absence is structure" (ml
          [ "let null = 1" ]))
    , ("gap 146 (fixed): but a name beginning with it is a name, and a key may be it", mlCompiles (ml
          [ "let null_result = 1"
          , "let out : Document ="
          , "  null = null_result" ]) "{\"null\": 1}")
    , ("gap 145 (was): an error inside a parenthesised type is reported at its parenthesis",
          fixedGap $ refusedWith "line 1, col 29" "(Array" "let f (p : Record makers -> (Array Text ∩ <0 -> Text>) ..) = 1")
    , ("gap 145 (fixed): an error inside a parenthesised type is reported where it is",
          refusedWith "line 1, col 43" "<0 -> " "let f (p : Record makers -> (Array Text ∩ <0 -> Text>) ..) = 1")
    , ("gap 145 (fixed): and a type in parentheses after a key is read",
          mlCompiles (ml [ "let f (p : Record makers -> (Array Text ∩ Size (Gt 0)) ..) : Number = 1"
                         , "let out : Document ="
                         , "  a = f (makers = [ \"Rembrandt\" ])" ]) "{\"a\": 1}")
    , ("a parameter named alone in a later one's type is shown as the caller's value", mlFails (ml
          [ "let span (begun : Number) (ended : Gt begun) : Number = ended"
          , "let out : Document ="
          , "  a = span 1863 1862" ]) ["expectedRefinement = \"Gt 1863\""])
    , ("gap 142 (was): but inside a compound type, by its name", fixedGap $ mlFails (ml
          [ "let span (begun : Number) (ended : Number ∩ Gt begun) : Number = ended"
          , "let out : Document ="
          , "  a = span 1863 1862" ]) ["expectedRefinement = \"Gt Begun\""])
    , ("gap 142 (fixed): inside a compound type too, as the caller's value", mlFails (ml
          [ "let span (begun : Number) (ended : Number ∩ Gt begun) : Number = ended"
          , "let out : Document ="
          , "  a = span 1863 1862" ])
          ["expectedRefinement = \"Gt 1863\"", "stepType = Applied \"gt\" [Is (IsNumber 1863.0)]"])
    , ("a refinement failed directly is told its doc as the rule it broke", mlFails (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = 18930 :: Year" ]) ["A year between 1000 and 2100."])
    , ("gap 141 (was): but failed inside another refinement, its doc is not told", fixedGap $ mlFailsWithout (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "refinement Work ="
          , "  doc \"A work, with its year.\""
          , "  Record year -> Year"
          , "let out : Document ="
          , "  a = (year = 18930) :: Work" ]) "A year between 1000 and 2100.")
    , ("gap 141 (was): nor inside an array's type", fixedGap $ mlFailsWithout (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = [ 1863 | 18930 ] :: Array Year" ]) "A year between 1000 and 2100.")
    , ("gap 141 (fixed): every rule a failure crosses is stated, outermost first", mlFails (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "refinement Work ="
          , "  doc \"A work, with its year.\""
          , "  Record year -> Year"
          , "let out : Document ="
          , "  a = (year = 18930) :: Work" ])
          ["Work: A work, with its year.\\nYear: A year between 1000 and 2100."])
    , ("gap 141 (fixed): inside an array's type, the element's", mlFails (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = [ 1863 | 18930 ] :: Array Year" ]) ["Year: A year between 1000 and 2100."])
    , ("gap 141 (fixed): a refinement given arguments named as applied", mlFails (ml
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
    , ("gap 141 (fixed): a union outside both states none below it", mlFailsWithout (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = \"x\" :: Year ∪ Number" ]) "A year between")
    , ("gap 141 (fixed): nor a branch given up for one that holds", mlCompiles (ml
          [ "refinement Year ="
          , "  doc \"A year between 1000 and 2100.\""
          , "  Integer ∩ Gt 999 ∩ Lt 2101"
          , "let out : Document ="
          , "  a = 18930 :: Year ∪ Number" ]) "{\"a\": 18930}")
    , ("gap 139 (was): a refinement named as a built-in is silently ignored, the built-in asked",
          fixedGap $ mlCompiles (ml
          [ "refinement Text ="
          , "  doc \"Numbers, by this module's own name.\""
          , "  Number"
          , "let out : Document ="
          , "  a = \"a\" ∈ Text"
          , "  b = 1 ∈ Text" ]) "{\"a\": true, \"b\": false}")
    , ("gap 139 (fixed): it is refused at its name",
          refusedWith "line 1, col 12" "'Text' is a built-in refinement: name the refinement otherwise" (ml
          [ "refinement Text ="
          , "  doc \"Numbers, by this module's own name.\""
          , "  Number" ]))
    , ("gap 138 (fixed): adjoin, unbound, is answered with record/adjoin", mlFails (ml
          [ "let out : Document ="
          , "  r = adjoin (a = 1) (b = 2)" ]) ["record/adjoin r (k = v)"])
    , ("gap 138 (was): adjoin's hint writes adjoin r (k = v), which adjoin refuses", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = adjoin (a = 1) (b = 2)" ]) ["elements, which adjoin adds to an Array", "adjoin r (classified_as = t)"])
    , ("gap 133 (fixed): + of a text is refused naming ++ and to_string", mlFails (ml
          [ "let out : Document ="
          , "  r = \"Type \" + 1" ]) ["Texts are joined with ++", "to_string"])
    , ("gap 133 (fixed): and - of a date the two shifts", mlFails (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) - days 2" ]) ["shift/forward", "shift/backward"])
    , ("gap 133 (was): + of a text is refused as no number, naming no ++", fixedGap $ mlFailsWithout (ml
          [ "let out : Document ="
          , "  r = \"Type \" + 1" ]) "++")
    , ("gap 133 (was): nor does - of a date name shift/backward", fixedGap $ mlFailsWithout (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) - days 2" ]) "shift/backward")
    , ("gap 132 (fixed): an import may be qualified define, as any name", mlCompiles (ml
          [ "import std/text as define"
          , "let out : Document ="
          , "  r = define/length \"abc\"" ]) "{\"r\": 3}")
    , ("gap 132 (was): an import qualified define is refused, for the Lisp's define/ keywords ML has none of", fixedGap $ mlFails (ml
          [ "import lib/define"
          , "let out : Document ="
          , "  r = 1" ]) ["which begins the keywords define/procedure"])
    , ("a parameter may be typed Function", mlCompiles (ml
          [ "let f (p : Function) ="
          , "  doc \"d\""
          , "  1"
          , "let out : Document ="
          , "  a = 1" ]) "{\"a\": 1}")
      -- Gap 131 was fixed by reading λ as fn. A later break kept λ for λx. e, so it is refused as itself
    , ("λ standing alone is kept for the function a binder will close, so refused", refusedWith "line 3, col 15" "is kept for a function" (ml
          [ "let out : Document ="
          , "  r = inc 1"
          , "  where inc = λ x => x + 1" ]))
    , ("gap 130 (fixed): an array pattern's literal element is matched by value", mlCompiles (ml
          [ "let out : Document ="
          , "  r = [ 2 + 4 | 3 ] | [ 6 | ?x ] = x"
          , "                    | otherwise = 0" ]) "{\"r\": 3}")
    , ("gap 130 (was): an array pattern holds binders only, a literal element refused", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = [ 2 + 4 | 3 ] | [ 6 | ?x ] = x"
          , "                    | otherwise = 0" ]))
    , ("gap 117 (fixed): a where alone on its line binds at its column", mlCompiles (ml
          [ "let f x ="
          , "  y + 1"
          , "  where"
          , "  y = x"
          , "let out : Document ="
          , "  r = f 1" ]) "{\"r\": 2}")
    , ("gap 117 (was): a where alone on its line, its bindings at its column, after an expression is refused", fixedGap $ mlFailsToParse (ml
          [ "let f x ="
          , "  y + 1"
          , "  where"
          , "  y = x"
          , "let out : Document ="
          , "  r = f 1" ]))
    , ("gap 115 (fixed): a built-in given a record holding an error reports that error", mlFails (ml
          [ "import std/record"
          , "let out : Document ="
          , "  r = record/adjoin (k = 1) (k = 2; k = 3)" ]) ["written twice"])
    , ("gap 115 (was): a built-in given a record holding an error reports a type failure, not the error", fixedGap $ mlFails (ml
          [ "import std/record"
          , "let out : Document ="
          , "  r = record/adjoin (k = 1) (k = 2; k = 3)" ]) ["expectedRefinement = \"Data \\8745 Record\", actualRefinement = \"Record\""])
    , ("gap 114 (fixed): a ) closes a set-builder before its >", mlCompiles (ml
          [ "refinement R = <r ∈ Number : (r == 2)>"
          , "let out : Document ="
          , "  r = 1" ]) "{\"r\": 1}")
    , ("gap 114 (was): a ) before an operator's character is refused, closing a set-builder", fixedGap $ mlFailsToParse (ml
          [ "refinement R = <r ∈ Number : (r == 2)>"
          , "let out : Document ="
          , "  r = 1" ]))
    , ("gap 113 (fixed): a let bound to a fn is that function, called", mlCompiles (ml
          [ "let add_one = fn n => n + 1"
          , "let out : Document ="
          , "  r = add_one 2" ]) "{\"r\": 3}")
    , ("gap 113 (was): a let bound to a fn is a constant, and a call of it refused", fixedGap $ mlFails (ml
          [ "let add_one = fn n => n + 1"
          , "let out : Document ="
          , "  r = add_one 2" ]) ["IncorrectArity"])
    , ("gap 111 (fixed): pairs between bars in an array are records, its elements", mlCompiles (ml
          [ "let out : Document ="
          , "  r = [key = 1 | key2 = 2]" ]) "{\"r\": [{\"key\": 1}, {\"key2\": 2}]}")
    , ("gap 111 (was): pairs between bars in an array are read as a case on the first's value", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = [key = 1 | key2 = 2]" ]) ["terminal 'otherwise'"])
    , ("gap 110 (fixed): an export's name left of the first is refused out of their block",
          refusedWith "line 2, col 3" "the lines of the block above it are at column 8" (ml [ "export a", "  b", "let a = 1", "let b = 2" ]))
    , ("gap 110 (was): an export's name left of the first is refused as a definition right of column 1",
          fixedGap $ refusedWith "line 2, col 3" "a module's definitions begin at column 1" (ml [ "export a", "  b", "let a = 1", "let b = 2" ]))
    , ("gap 109 (fixed): a refinement named in lower case is refused naming Big-Kebab-Case",
          refusedWith "line 1, col 12" "the refinement's name, a type's, in Big-Kebab-Case" "refinement big = Gt 10")
    , ("gap 109 (was): a refinement named in lower case is refused naming nothing expected",
          fixedGap $ refusedWith "line 1, col 12" "unexpected 'b'\"" "refinement big = Gt 10")
    , ("gap 108 (fixed): a pair with no value is refused at its =",
          refusedWith "line 2, col 5" "This = has no value after it" (ml [ "let r =", "  a =" ]))
    , ("gap 108 (was): a pair with no value, at the input's end, is an unknown parse error",
          fixedGap $ refusedWith "line 3, col 1" "unknown parse error" (ml [ "let r =", "  a =" ]))
    , ("gap 107 (fixed): a token left over mid-line is refused as unexpected there",
          refusedWith "line 1, col 9" "unexpected '/'" "import a//b")
    , ("gap 107 (was): a token left over mid-line is refused as a definition right of column 1",
          fixedGap $ refusedWith "line 1, col 9" "a module's definitions begin at column 1" "import a//b")
    , ("gap 106 (fixed): input ending inside a form says the input ended",
          refusedWith "line 2, col 1" "unexpected end of input" (ml [ "let n = (1 + 2" ]))
    , ("gap 106 (was): input ending inside a form is refused as a line offside",
          fixedGap $ refusedWith "line 2, col 1" "This line is at column 1, but it goes on the item above it" (ml [ "let n = (1 + 2" ]))
    , ("gap 105 (was): a document of several lines is refused with a hint in the Lisp's syntax", fixedGap $ mlFails (ml
          [ "let f r = r"
          , "let out : Document ="
          , "  f"
          , "  a = 1" ]) ["(document out (:key value ...))"])
    , ("gap 105 (fixed): such a document is hinted to write its pairs as a record's lines", mlFails (ml
          [ "let f r = r"
          , "let out : Document ="
          , "  f"
          , "  a = 1" ]) ["Perhaps write its pairs as the record's lines below the =, each key = value"])
    , ("gap 105 (fixed): and date + duration is hinted the shifts, in ML", mlFails (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) + days 2" ]) ["shift/forward d (days 1)"])
    , ("gap 105 (was): and date + duration is warned of as the Lisp's (+ date duration)", fixedGap $ mlWarns (ml
          [ "let out : Document ="
          , "  r = (\"2019-07-19T00:00:00Z\" :: Date) + days 2" ]) "(+ date duration)")
    , ("gap 105 (was): and a body of two results is hinted to return the Lisp's array (1 2)", fixedGap $ mlFails (ml
          [ "let f x ="
          , "  1"
          , "  2"
          , "let out : Document ="
          , "  r = f 1" ]) ["(1 2) instead of 1 2"])
    , ("gap 105 (fixed): a body of two results is hinted to return an array of them", mlFails (ml
          [ "let f x ="
          , "  1"
          , "  2"
          , "let out : Document ="
          , "  r = f 1" ]) ["[ 1 | 2 ] instead of 1 and 2"])
    , ("gap 103 (fixed): a line at its block's column is refused in layout's words",
          refusedWith "line 2, col 9" "stands right of its column" (ml [ "let r = [ 1", "        | 2 ]" ]))
    , ("gap 103 (was): a line at its block's column, offside, is refused in Megaparsec's words",
          fixedGap $ refusedWith "line 2, col 9" "this line is at column 9, not right of 9" (ml [ "let r = [ 1", "        | 2 ]" ]))
    , ("gap 102 (fixed): pairs on one line are refused, told to separate them by ;",
          refusedWith "line 1, col 15" "Items on one line are separated by ;" "let r = a = 1 b = 2")
    , ("gap 102 (was): pairs on one line outside ( ) are refused as a line out of its block",
          fixedGap $ refusedWith "line 1, col 15" "This line is at column 15, but the lines of the block above it are at column 9"
                      "let r = a = 1 b = 2")
    , ("gap 101 (fixed): a refinement is an argument in an expression, asks Big", mlCompiles (ml
          [ "refinement Big = Gt 10"
          , "let out : Document ="
          , "  r = filter [ 5 | 50 ] (asks Big)" ]) "{\"r\": [50]}")
    , ("gap 101 (fixed): and a built-in refinement, asks Number", mlCompiles (ml
          [ "let out : Document ="
          , "  r = forall [ 1 ] (asks Number)" ]) "{\"r\": true}")
    , ("gap 101 (fixed): and a type applied, asks (Gt 1)", mlCompiles (ml
          [ "let out : Document ="
          , "  r = forall [ 2 ] (asks (Gt 1))" ]) "{\"r\": true}")
    , ("gap 101 (was): a refinement is no argument in an expression, asks Big", fixedGap $ mlFailsToParse (ml
          [ "refinement Big = Gt 10"
          , "let out : Document ="
          , "  r = filter [ 5 | 50 ] (asks Big)" ]))
    , ("gap 101 (was): a built-in refinement is no value, asks Number", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = forall [ 1 ] (asks Number)" ]) ["'number' is not bound here"])
    , ("gap 101 (was): a type applied, given as a value, is a call, asks (Gt 1)", fixedGap $ mlFails (ml
          [ "let out : Document ="
          , "  r = forall [ 2 ] (asks (Gt 1))" ]) ["gt takes two operands"])
    , ("gap 100 (fixed): a let right of column 1 is refused, pointing to where",
          refusedWith "line 2, col 3" "it goes on no line above it" (ml [ "let a = 1", "  let b = 2", "let out : Document =", "  r = b" ]))
    , ("gap 100 (was): a let right of column 1 is read as a definition of its own", fixedGap $ mlCompiles (ml
          [ "let a = 1"
          , "  let b = 2"
          , "let out : Document ="
          , "  r = b" ]) "{\"r\": 2}")
    , ("gap 99 (fixed): a key beginning with @ after an inline record's first pair is read", mlCompiles (ml
          [ "let out : Document ="
          , "  r = (a = 1; @id = 2)" ]) "{\"r\": {\"a\": 1, \"@id\": 2}}")
    , ("gap 99 (was): a key beginning with @ after an inline record's first pair is refused", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  r = (a = 1; @id = 2)" ]))
    , ("gap 98 (was): a text has no \\r escape, read as r", fixedGap $ mlCompiles "let out : Document =\n  r = \"a\\rb\"\n" "{\"r\": \"arb\"}")
    , ("gap 98 (fixed): a text's escapes, \\r among them",         mlCompiles "let out : Document =\n  r = \"a\\rb\\tc\\\"d\\\\e\"\n" "{\"r\": \"a\\rb\\tc\\\"d\\\\e\"}")
    , ("gap 98 (fixed): and a code point, \\u{2028}",              mlCompiles "let out : Document =\n  r = \"a\\u{2028}b\\u{1}c\"\n" "{\"r\": \"a\x2028\&b\\u0001c\"}")
    , ("gap 98 (fixed): an escape it does not know is refused",    mlFailsToParse "let out : Document =\n  r = \"a\\qb\"\n")
    , ("gap 98 (fixed): and the printer writes them so",           printsWith "let out : Document =\n  r = \"a\\rb\\u{2028}c\"\n" "\"a\\rb\\u{2028}c\"")
    , ("gap 97 (was): x == \"print\" in a body is read as Eq \"print\", not its singleton", fixedGap $ mlWarns (ml
          [ "refinement Kind ="
          , "  doc \"A kind.\""
          , "  <x ∈ Text : x == \"print\" or x == \"painting\">"
          , "let out : Document ="
          , "  ok = 1" ]) "Eq \\\"print\\\"")
    , ("gap 97 (fixed): a text compared is its singleton",         mlWarns (ml
          [ "refinement Kind ="
          , "  doc \"A kind.\""
          , "  <x ∈ Text : x == \"print\" or x == \"painting\">"
          , "let out : Document ="
          , "  ok = 1" ]) "\\\"print\\\" \\8746 \\\"painting\\\"")
    , ("gap 96 (was): a qualified type after ∈ is refused", fixedGap $ mlFailsToParse qualifiedAsked)
    , ("gap 96 (fixed): a qualified type is asked",                mlCompiles qualifiedAsked "{\"r\": true}")
    , ("gap 95 (was): .. right before a set-builder's > is refused", fixedGap $ mlFailsToParse openBeforeClose)
    , ("gap 95 (fixed): an open record type ends a set-builder",   mlCompiles openBeforeClose "{\"r\": true}")
    , ("gap 94 (fixed): a nested record's where is its own, the document's after it the document's", mlCompiles (ml
          [ "let out : Document ="
          , "  y     = x"
          , "  inner ="
          , "    z = w"
          , "    where w = \"inner\""
          , "  where x = \"outer\"" ]) "{\"y\": \"outer\", \"inner\": {\"z\": \"inner\"}}")
    , ("gap 94 (fixed): alone, a nested record's where scopes over its lines only", importsFailAt "SCP0000" ("inline-test", 2, 11) [] [] (ml
          [ "let out : Document ="
          , "  y     = x"
          , "  inner ="
          , "    z = x"
          , "    where x = \"inner\"" ]))
    , ("gap 94 (was): a where after a nested record's own is refused", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "  y     = x"
          , "  inner ="
          , "    z = w"
          , "    where w = \"inner\""
          , "  where x = \"outer\"" ]))
    , ("gap 94 (was): alone, a nested record's where scopes over the whole document, silently", fixedGap $ mlCompiles (ml
          [ "let out : Document ="
          , "  y     = x"
          , "  inner ="
          , "    z = x"
          , "    where x = \"inner\"" ]) "{\"y\": \"inner\", \"inner\": {\"z\": \"inner\"}}")
    , ("gap 90 (was): an import has no other name, as", fixedGap $ mlFailsToParse "import aat/currency/iso as currency_iso\nlet g : Document =\n  r = 1\n")
    , ("gap 90 (fixed): an import under another name, as", mlCompiles "import aat/currency/iso as currency_iso\nlet out : Document =\n  r = currency_iso/us_dollars\n"
                                                   "{\"r\": {\"id\": \"http://vocab.getty.edu/aat/300411994\", \"type\": \"Currency\", \"_label\": \"US Dollars\", \"notation\": \"USD\"}}")
    , ("gap 90 (fixed): and the printer writes it so", printsWith "import aat/currency/iso as currency_iso\nlet out : Document =\n  r = 1\n"
                                                   "import aat/currency/iso as currency_iso\n")
    , ("gap 89 (fixed): a number has an exponent, 1e308 and 2.5e-3", compilesToJSON "let g : Document =\n  big = 1e308\n  small = 2.5e-3\n"
                                                                   "{\"big\": 1.0e308, \"small\": 0.0025}")
    , ("gap 89 (was): a number has no exponent, 1e308", fixedGap $ mlFailsToParse "let g : Document =\n  big = 1e308\n")
    , ("gap 87 (was): an export cannot name a refinement as a type", fixedGap $ mlFailsToParse exportsTitled)
    , ("gap 87 (fixed): an export names a refinement as a type", mlCompiles exportsTitled "{\"titled\": true}")
    , ("gap 87 (fixed): and the printer writes it so", printsWith exportsTitled "export Titled\n")
    , ("gap 85 (fixed): in a set-builder, x ∈ Has k and x ∈ ( … ) is read", mlCompiles (ml
          [ "refinement P = <w ∈ Record : w ∈ Has a and w ∈ (Record a -> Number ..)>"
          , "let out : Document ="
          , "  r = (a = 1) ∈ P" ]) "{\"r\": true}")
    , ("gap 85 (was): in a set-builder, x ∈ Has k and x ∈ ( … ) is refused", fixedGap $ mlFailsToParse (ml
          [ "refinement P = <w ∈ Record : w ∈ Has a and w ∈ (Record a -> Number ..)>" ]))
    , ("gap 84 (fixed): a boolean is read in a type", mlCompiles (ml
          [ "let f (x : true) = x"
          , "let out : Document ="
          , "  r = f true" ]) "{\"r\": true}")
    , ("gap 84 (was): a boolean has no spelling in a type", fixedGap $ mlFailsToParse "let f (x : true) = x")
    , ("gap 82 (fixed): an error in a parameter's type is reported in the type",
          refusedWith "line 1, col 18" "unexpected ']'" "let f (x : Array ]) = x")
    , ("gap 82 (was): an error in a parameter's type is reported at its (", fixedGap $ refusedWith "line 1, col 7" "unexpected '('"
          "let f (x : Array ]) = x")
    , ("gap 81 (fixed): a value's name alone is a type, a type variable", mlCompiles (ml
          [ "let f (xs : Array (Number ∩ α)) : α = xs"
          , "let out : Document ="
          , "  r = 1" ]) "{\"r\": 1}")
    , ("gap 81 (was): a value's name alone is no type, a or count", fixedGap $ mlFailsToParse
          "let f (xs : Array (Number ∩ α)) : α = xs")
    , ("gap 80 (fixed): a key holds a hyphen, sitter-null", mlCompiles (ml
          [ "let out : Document ="
          , "    sitter-null = true" ]) "{\"sitter-null\": true}")
    , ("gap 80 (was): a key with a hyphen has no spelling, read as a subtraction", fixedGap $ mlFailsToParse (ml
          [ "let out : Document ="
          , "    sitter-null = true" ]))
    , ("gap 77 (fixed): a case given as an argument is judged by nothing stated", compilesToJSON
                                                                   "let label (x : Number) : Text =\n  to_string (x | 1 = 2 | otherwise = 3)\nlet g : Document =\n  a = label 1\n"
                                                                   "{\"a\": \"2\"}")
    , ("gap 77 (fixed): and warned of by nothing",              compilesWithoutWarnings
                                                                   "let label (x : Number) : Text =\n  to_string (x | 1 = 2 | otherwise = 3)\nlet g : Document =\n  a = label 1\n")
    , ("gap 77 (was): a case given as an argument is judged against the function's result", fixedGap $ warnsWith "This branch gives 2, outside Text"
                                                                   "let label (x : Number) : Text =\n  to_string (x | 1 = 2 | otherwise = 3)\nlet g : Document =\n  a = label 1\n")
    , ("gap 76 (was): a constant in a signature's type reads the caller's name in its place", fixedGap $ failsWith "expectedRefinement = \"Gt 100\""
                                                                   (cutoff <> "let g : Document =\n  a = f 50\n  where cutoff = 100\n"))
    , ("gap 76 (was): and a type variable the caller's value of its name", fixedGap $ failsWith "expectedRefinement = \"1\""
                                                                   "let f (x : A) : A =\n  doc \"d\"\n  x\nlet g : Document =\n  a = f 1\n  b = f \"s\"\n")
    , ("gap 76 (fixed): a signature's constant is its own",         compilesToJSON (cutoff <> "let g : Document =\n  a = f 50\n  where cutoff = 100\n")
                                                                   "{\"a\": 50}")
    , ("gap 76 (fixed): and its variable a variable, beside any key", compilesToJSON "let f (x : A) : A =\n  doc \"d\"\n  x\nlet g : Document =\n  a = f 1\n  b = f \"s\"\n"
                                                                   "{\"a\": 1, \"b\": \"s\"}")
    , ("gap 75 (fixed): a function named where a relation takes a value is no value written", failsWith "is a value written"
                                                                   (half <> "let f (n : Gt Half) =\n  doc \"d\"\n  n\nlet g : Document =\n  a = 1\n"))
    , ("gap 75 (was): and again, as no refinement",               fixedGap $ failsWith "'Half' is a function, not a refinement"
                                                                   (half <> "let f (n : Gt Half) =\n  doc \"d\"\n  n\nlet g : Document =\n  a = 1\n"))
    , ("gap 74 (fixed): an earlier argument refused is refused",    failsWith "expectedRefinement = \"Number\""
                                                                   (later <> "let g : Document =\n  a = later \"x\" 5\n"))
    , ("gap 74 (was): and again, as no value, in the type that names it", fixedGap $ failsWith "is a value written"
                                                                   (later <> "let g : Document =\n  a = later \"x\" 5\n"))
    , ("gap 73 (fixed): a parameter's type finds the parameter before it", compilesToJSON
                                                                   (later <> "let g : Document =\n  a = later 1 5\n") "{\"a\": 5}")
    , ("gap 73 (fixed): never the caller's name in its place, taking what holds", compilesToJSON
                                                                   (later <> "let g : Document =\n  a = later 1 5\n  where n = 100\n") "{\"a\": 5}")
    , ("gap 73 (fixed): and refusing what does not",              failsWith "expectedRefinement = \"Gt 9\""
                                                                   (later <> "let g : Document =\n  a = later 9 5\n  where n = 0\n"))
    , ("gap 73 (was): a parameter's type, named nothing by its caller, finds no parameter before it", fixedGap $ failsWith "is a value written"
                                                                   (later <> "let g : Document =\n  a = later 1 5\n"))
    , ("gap 73 (was): it reads the caller's name in its place, refusing what holds", fixedGap $ failsWith "expectedRefinement = \"Gt "
                                                                   (later <> "let g : Document =\n  a = later 1 5\n  where n = 100\n"))
    , ("gap 73 (was): and taking what does not",                  fixedGap $ compilesToJSON
                                                                   (later <> "let g : Document =\n  a = later 9 5\n  where n = 0\n") "{\"a\": 5}")
    , ("gap 72 (was): a record holding a function is asked as a record and as data", fixedGap $ compilesToJSON "let ops (n : Number) =\n  inc = fn x => x + n\nlet g : Document =\n  a = ops 2 ∈ Record\n  b = ops 2 ∈ Data\n"
                                                                   "{\"a\": true, \"b\": true}")
    , ("gap 72 (fixed): asked as data, it is not, data being checked through", compilesToJSON "let ops (n : Number) =\n  inc = fn x => x + n\nlet g : Document =\n  a = ops 2 ∈ Record\n  b = ops 2 ∈ Data\n"
                                                                   "{\"a\": true, \"b\": false}")
    , ("gap 72 (was): though asserted a record, it is refused",   fixedGap $ failsWith "a procedure"
                                                                   "let ops (n : Number) =\n  inc = fn x => x + n\nlet f (r : Record) = 1\nlet g : Document =\n  a = f (ops 2)\n")
    , ("gap 69 (fixed): Russell's refinement compiles, warned of by nothing", compilesWithoutWarnings
                                                                   "refinement Russell =\n  doc \"The refinements not in themselves.\"\n  <r ∈ Refinement : not (r ∈ R)>\nlet g : Document =\n  r = 1\n")
    , ("gap 69 (was): a body asking its subject of itself is offered as a type naming the subject", fixedGap $ warnsWith "Refinement ∖ R"
                                                                   "refinement Russell =\n  doc \"The refinements not in themselves.\"\n  <r ∈ Refinement : not (r ∈ R)>\nlet g : Document =\n  r = 1\n")
    , ("gap 68 (fixed): a name heading a case branch asks itself of the subject", compilesToJSON
                                                                   "let g : Document =\n  r = 20\n        | Number = \"a number\"\n        | otherwise = \"other\"\n"
                                                                   "{\"r\": \"a number\"}")
    , ("gap 68 (was): a name heading a case branch is an inexhaustive case", fixedGap $ failsWith "Guard condition operator missing from internal builtin registry"
                                                                   "let g : Document =\n  r = 20\n        | Number = \"a number\"\n        | otherwise = \"other\"\n")
    , ("gap 67 (fixed): a refinement recursive through its subject's type compiles", compilesToJSON nameTree
                                                                   "{\"r\": {\"type\": \"Name\", \"part\": [{\"type\": \"Name\", \"content\": \"Manet\"}]}}")
    , ("gap 67 (was): a refinement recursive through its subject's type is refused", fixedGap $ failsWith "calls itself" nameTree)
    , ("gap 66 (fixed): a date shifted before the year 0 is refused", failsWith "a date from the year 0 on"
                                                                   "let g : Document =\n  r = shift/backward \"0001-01-01T00:00:00Z\" (years 2)\n")
    , ("gap 66 (was): a date shifted before the year 0 is no date", fixedGap $ compilesToJSON "let g : Document =\n  r = shift/backward \"0001-01-01T00:00:00Z\" (years 2)\n"
                                                                   "{\"r\": \"-0001-01-01T00:00:00Z\"}")
    , ("gap 65 (was): arrays holding a function are never equal", fixedGap $ compilesToJSON "let g : Document =\n  r = xs == xs\n  where xs = map [ 1 ] (fn x => not)\n"
                                                                   "{\"r\": false}")
    , ("gap 65 (fixed): eq takes data, so an array holding a function is outside its domain", failsWith "expectedRefinement = \"Data\""
                                                                   "let g : Document =\n  r = xs == xs\n  where xs = map [ 1 ] (fn x => not)\n")
    , ("gap 64 (fixed): a unit of a negative amount is refused, a natural required", failsWith "expectedRefinement = \"Natural\""
                                                                   "let g : Document =\n  r = days (0 - 2)\n")
    , ("gap 64 (was): a unit of a negative amount is no duration", fixedGap $ compilesToJSON "let g : Document =\n  r = days (0 - 2)\n"
                                                                   "{\"r\": \"-P2D\"}")
    , ("gap 63 (fixed): a unit of an infinite amount is refused", failsWith "expectedRefinement = \"Natural\""
                                                                   "let g : Document =\n  r = days (1e308 * 10)\n")
    , ("gap 63 (was): a unit of an infinite amount is a duration of 309 digits", fixedGap $ compilesToJSON "let g : Document =\n  r = days (100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000.0 * 10)\n"
                                                                   ("{\"r\": \"P17976931348623160" <> T.replicate 292 "0" <> "D\"}"))
    , ("gap 62 (fixed): an error inside an array is that error, where it was made", importsFailTimes 1 [] totalOfError)
    , ("gap 62 (was): an error inside an array is a second error at its check", fixedGap $ failsWith "given = \"an array whose element 1 is an error\""
                                                                   totalOfError)
    , ("gap 61 (fixed): a function at a key is reported where it is written", importsFailAt "TYP0000" ("inline-test", 2, 7) ["data"] []
                                                                   "let g : Document =\n  f = (+)\n")
    , ("gap 61 (was): a function at a key is reported at its document", fixedGap $ importsFailAt "TYP0000" ("inline-test", 1, 1) ["is a function, not data"] []
                                                                   "let g : Document =\n  f = (+)\n")
    , ("gap 60 (fixed): a value that is not data is told data is expected", importsFailAt "TYP0000" ("inline-test", 2, 7) ["data", "procedure"] []
                                                                   "let g : Document =\n  r = [ (fn n => n) | \"x\" ]\n")
    , ("gap 60 (was): a type mismatch lists eight built-in refinements", fixedGap $ failsWith "built-in refinements are string, number, boolean, uri, date, record, array and function."
                                                                   "let g : Document =\n  r = [ (fn n => n) | \"x\" ]\n")
    , ("gap 60 (was): and a function in the output is 'not a value'", fixedGap $ failsWith "is a function, not a value"
                                                                   "let g : Document =\n  f = (+)\n")
    , ("gap 59 (fixed): an array that fails a refinement is given as an array", failsWith "an array" nonEmpty)
    , ("gap 59 (was): an array that fails a refinement is 'a array'", fixedGap $ failsWith "a array" nonEmpty)
    , ("gap 54 (fixed): validate refuses a timespan's date that is not one", withTests 1 . property $
                                                    case validate "t.json" "{\"timespan\": {\"begin_of_the_begin\": \"hello\"}}" defaultOptions of
                                                        Left err -> annotateShow err >> assert ("Invalid ISO 8601" `T.isInfixOf` T.pack (show err))
                                                        Right _  -> failure)
    , ("gap 54 (was): validate keeps a timespan's date that is not one", fixedGap . withTests 1 . property $
                                                    fmap (T.isInfixOf "\"begin_of_the_begin\": \"hello\"" . TL.toStrict)
                                                         (validate "t.json" "{\"timespan\": {\"begin_of_the_begin\": \"hello\"}}" defaultOptions)
                                                    === Right True)
    , ("gap 53 (fixed): a date before the year 1000 keeps its leading zeros", compilesToJSON "let g : Document =\n  d = \"0079-08-24T12:00:00Z\" :: Date\n"
                                                                   "{\"d\": \"0079-08-24T12:00:00Z\"}")
    , ("gap 53 (was): a #date before the year 1000 loses its leading zeros", fixedGap $ compilesToJSON "let g : Document =\n  d = \"0079-08-24T12:00:00Z\" :: Date\n"
                                                                   "{\"d\": \"79-08-24T12:00:00Z\"}")
    , ("gap 50 (fixed): an assertion failing inside a refinement asked stays that error", failsWith "expectedRefinement = \"Text\"" labelledAsked)
    , ("gap 50 (was): asking is false when an assertion inside the refinement fails", fixedGap $ compilesToJSON labelledAsked "{\"r\": false}")
    , ("gap 48 (fixed): a whole number is written whole, and a small fraction in decimal", compilesToJSON
                                                                   "let g : Document =\n  a = 9999999\n  b = 10000000\n  c = 123456789\n  r = 0.00001\n"
                                                                   "{\"a\": 9999999, \"b\": 10000000, \"c\": 123456789, \"r\": 0.00001}")
    , ("gap 48 (was): a whole number of ten million or more is written in scientific notation", fixedGap $ compilesToJSON "let g : Document =\n  a = 9999999\n  b = 10000000\n  c = 123456789\n"
                                                                   "{\"a\": 9999999, \"b\": 1.0e7, \"c\": 1.23456789e8}")
    , ("gap 48 (was): and so is a small fraction", fixedGap $ compilesToJSON "let g : Document =\n  r = 0.00001\n"
                                                                   "{\"r\": 1.0e-5}")
    , ("gap 47 (fixed): a name that begins with null or true is a name", compilesToJSON
                                                                   "let null_result x = x\nlet truer x = x\nlet g : Document =\n  r = null_result 1\n  s = truer 2\n"
                                                                   "{\"r\": 1, \"s\": 2}")
    , ("gap 47 (fixed): and a document named so",  compilesToJSON "let null_results : Document =\n  r = 1\nlet g : Document =\n  r = 2\n" "{\"r\": 2}")
    , ("gap 47 (fixed): and a key named so",       compilesToJSON "let g : Document =\n  null-ish = 1\n" "{\"null-ish\": 1}")
    , ("gap 46 (fixed): an unknown top-level word is refused with what a top level begins with",
          refusedWith "line 1, col 1" "or end of input" (ml [ "foo f = 1", "let g : Document =", "  r = 1" ]))
    , ("gap 44 (fixed): an uncalled function's unbound name is reported", importsFailAt "SCP0000" ("inline-test", 1, 9) ["nope"] []
                                                                   "let f = nope\nlet g : Document =\n  r = 1\n")
    , ("gap 44 (fixed): and its wrong arity",      importsFailAt "SCP0002" ("inline-test", 2, 9) [] []
                                                                   "let f x = x\nlet h = f 1 2\nlet g : Document =\n  r = 1\n")
    , ("gap 44 (fixed): and an untaken branch's unbound name", importsFailAt "SCP0000" ("inline-test", 4, 23) ["nope"] []
                                                                   "let g : Document =\n  r = 1\n        | Eq 1 = \"a\"\n        | otherwise = nope\n")
    , ("gap 44 (fixed): and an uncalled function's recursion", importsFailAt "TYP0000" ("inline-test", 1, 9) [] []
                                                                   "let f = f\nlet g : Document =\n  r = 1\n")
    , ("gap 44 (was): an uncalled function's unbound name", fixedGap $ compilesToJSON "let f = nope\nlet g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("gap 44 (was): and its wrong arity", fixedGap $ compilesToJSON "let f x = x\nlet h = f 1 2\nlet g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("gap 44 (was): an untaken branch's unbound name", fixedGap $ compilesToJSON "let g : Document =\n  r = 1\n        | Eq 1 = \"a\"\n        | otherwise = nope\n"
                                                                   "{\"r\": \"a\"}")
    , ("gap 44 (was): an uncalled function's recursion", fixedGap $ compilesToJSON "let f = f\nlet g : Document =\n  r = 1\n"
                                                                   "{\"r\": 1}")
    , ("a binding may be named map",                 compilesToJSON "let g : Document =\n  r = map\n  where map = 1\n"
                                                                   "{\"r\": 1}")
    , ("and a key named map",                        compilesToJSON "let g : Document =\n  map = 1\n"
                                                                   "{\"map\": 1}")
    , ("gap 43 (fixed): a bound map is called",  compilesToJSON "let g : Document =\n  r = map 1\n  where map = fn x => x\n" "{\"r\": 1}")
    , ("gap 41 (fixed): a string after (make record) is kept, without a warning", compilesWithoutWarnings "let g : Document =\n  r = [ empty :: Record | \"x\" ]\n")
    , ("gap 41 (fixed): and is the array's second value",            compilesToJSON "let g : Document =\n  r = [ empty :: Record | \"x\" ]\n"
                                                                   "{\"r\": [{}, \"x\"]}")
    , ("gap 39 (fixed): insert refuses a fractional index", failsWith "expectedRefinement = \"Integer\""
                                                                   "let g : Document =\n  r = insert [ 1 | 2 ] 1.5 \"x\"\n")
    , ("gap 39 (was): insert floors a fractional index", fixedGap $ compilesToJSON "let g : Document =\n  r = insert [ 1 | 2 ] 1.5 \"x\"\n"
                                                                   "{\"r\": [1, \"x\", 2]}")
    , ("gap 28 (fixed): a compact IRI key is one key", compilesToJSON "let g : Document =\n  crm:P2_has_type = 1\n" "{\"crm:P2_has_type\": 1}")
    , ("gap 24 (fixed): a date refuses a year of fewer than four digits", failsWith "expectedRefinement = \"Date\""
                                                                   "let g : Document =\n  d = \"81-01-01T00:00:00Z\" :: Date\n")
    , ("gap 24 (was): #date accepts a year of fewer than four digits", fixedGap $ compilesToJSON "let g : Document =\n  d = \"81-01-01T00:00:00Z\" :: Date\n"
                                                                                "{\"d\": \"81-01-01T00:00:00Z\"}")
    , ("gap 22 (fixed): a URI keeps its empty path segments", compilesToJSON
                                                                   "let g : Document =\n  u = \"https://a.org/x//y\" :: Uri\n  v = \"https://a.org//x\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org/x//y\", \"v\": \"https://a.org//x\"}")
    , ("gap 22 (was): a URI's empty path segment is dropped", fixedGap $ compilesToJSON "let g : Document =\n  u = \"https://a.org/x//y\" :: Uri\n"
                                                                      "{\"u\": \"https://a.org/x/y\"}")
    , ("gap 22 (was): so is a leading one",      fixedGap $ compilesToJSON "let g : Document =\n  u = \"https://a.org//x\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org/x\"}")
    , ("gap 21 (fixed): validate reads JSON's escapes, \\u and \\/", withTests 1 . property $
                                                    fmap (T.isInfixOf "\"k\": \"é/\"" . TL.toStrict)
                                                         (validate "t.json" "{\"k\": \"\\u00e9\\/\"}" defaultOptions)
                                                    === Right True)
    , ("gap 21 (fixed): and refuses a Haskell escape", withTests 1 . property $
                                                    assert (either (const True) (const False)
                                                                   (validate "t.json" "{\"k\": \"\\x41\"}" defaultOptions)))
    , ("gap 21 (was): validate rejects a \\u escape", fixedGap . withTests 1 . property $
                                                    assert (either (const True) (const False)
                                                                   (validate "t.json" "{\"k\": \"\\u00e9\"}" defaultOptions)))
    , ("gap 21 (was): and an escaped slash",    fixedGap . withTests 1 . property $
                                                    assert (either (const True) (const False)
                                                                   (validate "t.json" "{\"k\": \"\\/\"}" defaultOptions)))
    , ("gap 21 (was): but accepts a Haskell escape", fixedGap . withTests 1 . property $
                                                    fmap (T.isInfixOf "\"k\": \"A\"" . TL.toStrict)
                                                         (validate "t.json" "{\"k\": \"\\x41\"}" defaultOptions)
                                                    === Right True)
    , ("gap 19 (fixed): a text's quotes are escaped in the output", emitsExactly "let g : Document =\n  r = \"say \\\"hi\\\"\"\n"
                                                                   "\"say \\\"hi\\\"\"")
    , ("gap 17 (fixed): a URI keeps its empty root path", compilesToJSON "let g : Document =\n  u = \"https://a.org/\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org/\"}")
    , ("gap 17 (was): a URI's empty root path is dropped", fixedGap $ compilesToJSON "let g : Document =\n  u = \"https://a.org/\" :: Uri\n"
                                                                   "{\"u\": \"https://a.org\"}")
    , ("gap 15 (fixed): empty arrays are joined", compilesToJSON "import std/array\nlet g : Document =\n  r = array/join (empty :: Array) (empty :: Array)\n"
                                                                   "{\"r\": []}")
    , ("gap 10 (fixed): subtraction's hint names no internal type", failsWithout "L.Duration"
                                                              "let g : Document =\n  r = \"a\" - 1\n")
    , ("gap 10 (was): subtraction's hint names L.Duration", fixedGap $ failsWith "L.Duration"
                                                              "let g : Document =\n  r = \"a\" - 1\n")
    , ("gap 9 (fixed): a misspelt local name is given its suggestion", failsWith "Perhaps you meant"
                                                                 "let g : Document =\n  r = artst\n  where artist = 1\n")
    , ("gap 9 (was): no suggestion for a local name", fixedGap $ failsWithout "Perhaps you meant"
                                                                 "let g : Document =\n  r = artst\n  where artist = 1\n")
    , ("gap 8 (fixed): source is read as UTF-8, its accents kept", emitsExactly "let g : Document =\n  r = \"Café de la Nouvelle Athènes\"\n"
                                                                   "Café de la Nouvelle Athènes")
    , ("gap 7 (fixed): a key naming its parameter reads the parameter, not itself", compilesToJSON
                                                                   "let person (name : Text) = (name = name)\nlet g : Document =\n  r = person \"Manet\"\n"
                                                                   "{\"r\": {\"name\": \"Manet\"}}")
    , ("gap 6 (fixed): a key written twice is refused",  importsFailAt "SYN0000" ("inline-test", 3, 3) ["written twice"] []
                                                                   "let g : Document =\n  a = 1\n  a = 2\n")
    , ("gap 4 (fixed): a month back from the 31st clips to the shorter month's end", compilesToJSON
                                                                   "let g : Document =\n  r = shift/backward \"2026-03-31T00:00:00Z\" (months 1)\n"
                                                                   "{\"r\": \"2026-02-28T00:00:00Z\"}")
    , ("gap 1 (fixed): a context is a record, written as JSON-LD writes it", compilesToJSON
                                                                   ("let g : Document =\n  @context = (@vocab = \"https://linked.art/ns/terms/\";"
                                                                    <> " crm = \"http://www.cidoc-crm.org/cidoc-crm/\")\n  r = 1\n")
                                                                   ("{\"@context\": {\"@vocab\": \"https://linked.art/ns/terms/\","
                                                                    <> " \"crm\": \"http://www.cidoc-crm.org/cidoc-crm/\"}, \"r\": 1}"))
    ]


-- A signature whose second parameter's type names the first
later :: T.Text
later = "let later (n : Number) (m : Gt N) : Number =\n  doc \"d\"\n  m\n"

-- A procedure, to be named where a relation takes a value
half :: T.Text
half = "let half (x : Number) =\n  doc \"d\"\n  x\n"

-- A signature naming a constant
cutoff :: T.Text
cutoff = "let cutoff = 10\nlet f (x : Gt Cutoff) =\n  doc \"d\"\n  x\n"

-- The refinement Year, named
year :: R.Type
year = R.Named (R.RDefined "year")

-- A set-builder whose type ends in .. right before its >
openBeforeClose :: T.Text
openBeforeClose = ml
    [ "refinement Labelled = <r ∈ Record : r ∈ Record label -> Text ..>"
    , "let out : Document ="
    , "  r = (label = \"a\") ∈ Labelled" ]

-- A qualified type asked after ∈
qualifiedAsked :: T.Text
qualifiedAsked = ml
    [ "let out : Document ="
    , "  r = \"Amsterdam\" ∈ text/Contains \"dam\"" ]

-- A refinement naming itself at a key of its subject's type
nameTree :: T.Text
nameTree = ml
    [ "refinement Name-Tree ="
    , "  doc \"A Name, whose parts are Names.\""
    , "  <n ∈ Record type -> \"Name\"; content -> Text .."
      <> " ∪ Record type -> \"Name\"; part -> (Array Name-Tree) .. : true>"
    , "let g : Document ="
    , "  r = (type = \"Name\"; part = [ (type = \"Name\"; content = \"Manet\") ]) :: Name-Tree" ]

-- An array holding an error, given to a procedure that checks it
totalOfError :: T.Text
totalOfError = ml
    [ "let total (xs : Array Number) : Number = fold xs 0 (+)"
    , "let g : Document ="
    , "  r = total xs"
    , "  where xs = [ \"a\" :: Number ]" ]

-- The empty array asserted non-empty
nonEmpty :: T.Text
nonEmpty = ml
    [ "refinement Non-Empty ="
    , "  doc \"d\""
    , "  <xs ∈ Array : xs != [ ]>"
    , "let g : Document ="
    , "  a = [ ] :: Non-Empty" ]

-- A refinement whose body asserts, asked of a value the assertion fails
labelledAsked :: T.Text
labelledAsked = ml
    [ "refinement Labelled ="
    , "  doc \"d\""
    , "  <r ∈ Record label -> ?l .. : (l :: Text) == \"x\">"
    , "let g : Document ="
    , "  r = (label = 1) ∈ Labelled" ]

-- A module exporting a refinement with parameters, Vector, and one without, Year
vectors :: (T.Text, T.Text)
vectors = ("vector", ml
    [ "export Vector"
    , "       Year"
    , "refinement Vector (P : Refinement) (n : Natural) ="
    , "  doc \"An array of exactly n elements, each in P.\""
    , "  Array P ∩ Size n"
    , "refinement Year ="
    , "  doc \"A year.\""
    , "  Integer" ])

-- A module exporting a refinement as a type
exportsTitled :: T.Text
exportsTitled = ml
    [ "export Titled"
    , "refinement Titled = Record _label -> Text .."
    , "let out : Document ="
    , "  titled = (_label = \"A\") ∈ Titled" ]
