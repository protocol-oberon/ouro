-- The ML parser's own suite: the offside rule, and every form the grammar has, each read as the
-- compiler reads it. Four kinds of test: two spellings read to one tree (same); a program and the
-- document it writes (writes); a program refused while it is read, at its place, in its words
-- (refused); a program refused when compiled (fails). None needs the Lisp.
module Ouro.ParserTest
( offside
, declarations
, expressions
, recordsAndArrays
, types
, texts
, refusals
, reservedWords
, reservedTypes
, reservedSigns
) where

import           Data.Text                                 (Text)
import qualified Data.Text                                 as T
import qualified Data.Text.Lazy                            as TL
import           Hedgehog
import           Language.Ouroboros                        (CompilationResult (..), compile, defaultOptions, toJSON)
import           Language.Ouroboros.Internal.Canon         (canonicalModule)
import           Language.Ouroboros.Internal.Core.Error    (OuroError)
import           Language.Ouroboros.Internal.Core.Module   (Module (..))
import           Language.Ouroboros.Internal.Syntax.Fixity (builtinFixities, coherent, groupModule)
import qualified Language.Ouroboros.Internal.Syntax.Parser as ML
import           Utils                                     (squash)


-- The offside rule: a block's items stand at the column of its first, each item's tokens right of
-- it; a line deeper goes on with the item above; a line at the block's column begins the next.
offside :: Group
offside = Group "ML parser: the offside rule"
    [ -- A block's items, and where a block begins
      ("a record's pairs at one column",          writes (ml [ "let out : Document =", "  a = 1", "  b = 2" ]) "{\"a\": 1, \"b\": 2}")
    , ("a block begun on the = line",             same (ml [ "let r = a = 1", "        b = 2" ]) (ml [ "let r =", "  a = 1", "  b = 2" ]))
    , ("any column right of the item",            same (ml [ "let r =", "      a = 1", "      b = 2" ]) (ml [ "let r =", "  a = 1", "  b = 2" ]))
    , ("a nested block, deeper",                  same (ml [ "let r =", "  a =", "    b = 1", "  c = 2" ]) "let r = (a = (b = 1); c = 2)")
    , ("a block's end, its item's next sibling",  same (ml [ "let r =", "  a =", "    b = 1", "    c = 2", "  d = 3" ]) "let r = (a = (b = 1; c = 2); d = 3)")

      -- A line deeper goes on with the item above
    , ("a deeper line goes on with its item",     same (ml [ "let n =", "  1 +", "    2" ]) "let n = 1 + 2")
    , ("so does a call's argument",               same (ml [ "let n =", "  f 1", "    2" ]) "let n = f 1 2")
    , ("a pair's value, deeper",                  same (ml [ "let r =", "  a = 1 +", "      2" ]) "let r = (a = 1 + 2)")

      -- F#'s exception: an operator may begin a line at its item's column, followed by a space
    , ("an operator begins a line at its column", same (ml [ "let n =", "  1", "  + 2" ]) "let n = 1 + 2")
    , ("|> begins a line under its subject",      same (ml [ "let n =", "  xs", "  |> f", "  |> g 1" ]) "let n = xs |> f |> g 1")
    , ("with begins a line too",                  same (ml [ "let r =", "  base", "  with a = 1", "  with b = 2" ]) "let r = base with a = 1 with b = 2")
    , ("a key with @ at the column is a key",     writes (ml [ "let out : Document =", "  @id   = 1", "  @type = 2" ]) "{\"@id\": 1, \"@type\": 2}")

      -- What layout skips: blank lines and comments, wherever they stand
    , ("blank lines inside a block",              same (ml [ "let r =", "  a = 1", "", "", "  b = 2" ]) (ml [ "let r =", "  a = 1", "  b = 2" ]))
    , ("a comment line inside a block",           same (ml [ "let r =", "  a = 1", "  (* the next *)", "  b = 2" ]) (ml [ "let r =", "  a = 1", "  b = 2" ]))
    , ("a comment at another column",             same (ml [ "let r =", "  a = 1", "(* at column 1 *)", "  b = 2" ]) (ml [ "let r =", "  a = 1", "  b = 2" ]))
    , ("a comment after a line's tokens",         same (ml [ "let r =", "  a = 1 (* one *)", "  b = 2" ]) (ml [ "let r =", "  a = 1", "  b = 2" ]))
    , ("comments nest",                           same (ml [ "(* outer (* inner *) still *)", "let n = 1" ]) "let n = 1")

      -- where: at a block's column it scopes over the block; right of a pair, over its value
    , ("a where at the record's column, over it", writes (ml [ "let out : Document =", "  a = x", "  b = x + 1", "  where x = 1" ]) "{\"a\": 1, \"b\": 2}")
    , ("a where right of a pair, over its value", writes (ml [ "let out : Document =", "  a = x", "      where x = 1", "  b = 2" ]) "{\"a\": 1, \"b\": 2}")
    , ("a where under an expression's body",      writes (ml [ "let n =", "  x + 1", "  where x = 1", "let out : Document =", "  r = n" ]) "{\"r\": 2}")
    , ("its bindings aligned, one a line",        same (ml [ "let n =", "  a + b", "  where a = 1", "        b = 2" ]) (ml [ "let n =", "  a + b", "  where a = 1; b = 2" ]))
    , ("a where alone on its line, after an expression", writes (ml [ "let f x =", "  y + 1", "  where", "  y = x", "let out : Document =", "  r = f 1" ]) "{\"r\": 2}")
    , ("and after a record",                      writes (ml [ "let out : Document =", "  r = y", "  where", "  y = 1" ]) "{\"r\": 1}")
    , ("a binding sees the others",               writes (ml [ "let out : Document =", "  r = b", "  where a = 1", "        b = a + 1" ]) "{\"r\": 2}")

      -- F*'s layout: the result type on a line of its own, and the body after =
    , ("F*'s layout, the result's type alone",    same (ml [ "let f (x : Number)", "  : Number", "  = x + 1" ]) "let f (x : Number) : Number = x + 1")
    , ("a record body, its lines under its first", same (ml [ "let f (x : Number)", "  : Record", "  = a = x", "    b = 2" ])
                                                        (ml [ "let f (x : Number) : Record =", "  a = x", "  b = 2" ]))

      -- Out of place
    , ("a line one column too deep",              refused "line 3, col 4" "at column 4, but the lines of the block above it are at column 3"
                                                          (ml [ "let r =", "  a = 1", "   b = 2" ]))
    , ("a line between two blocks' columns",      refused "line 4, col 4" "at column 4, but the lines of the block above it are at column 5"
                                                          (ml [ "let r =", "  a =", "    b = 1", "   c = 2" ]))
    , ("two pairs on one line, no ; between",     refused "line 1, col 15" "Items on one line are separated by ;" "let r = a = 1 b = 2")
    , ("and in an array",                         refused "line 2, col 15" "Items on one line are separated by ;" (ml [ "let out : Document =", "  r = [ a = 1 b = 2 ]" ]))
    , ("in ( ), no ; between pairs",              refused "line 2, col 14" "Items on one line are separated by ;" (ml [ "let out : Document =", "  r = (a = 1 b = 2)" ]))
    , ("nor between a type's maplets",            refused "line 1, col 30" "Items on one line are separated by ;" "let f (r : Record a ↦ Number b ↦ Text ..) = r")
    , ("nor between a where's bindings",          refused "line 3, col 15" "Items on one line are separated by ;" (ml [ "let out : Document =", "  r = x + y", "  where x = 1 y = 2" ]))
    , ("a record nested on its line, no ( )",     refused "line 2, col 7" "A record in a value on its line is written in ( )" (ml [ "let out : Document =", "  r = x = (a = 1; b = 2); c = 3" ]))
    , ("a definition right of column 1",          refused "line 2, col 3" "a module's definitions begin at column 1" (ml [ "let a = 1", "  let b = 2" ]))
    , ("a line left of its block, inside an item", refused "line 3, col 2" "a module's definitions begin at column 1" (ml [ "let r =", "  a = f 1", " 2" ]))
    , ("a bar at its block's column, offside",    refused "line 2, col 9" "it goes on the item above it, which begins at column 9" (ml [ "let r = [ 1", "        | 2 ]" ]))
      -- A tab moves to the column after the next multiple of eight
    , ("a tab stands at column 9",                writes (ml [ "let out : Document =", "        a = 1", "\tb = 2" ]) "{\"a\": 1, \"b\": 2}")
    , ("so it is no block's column 3",            refused "line 3, col 9" "the lines of the block above it are at column 3" (ml [ "let out : Document =", "  a = 1", "\tb = 2" ]))
    ]


-- The declarations: let in each of its forms, refinement, import, export, infix, doc
declarations :: Group
declarations = Group "ML parser: declarations"
    [ ("a constant",                              writes (ml [ "let n = 1", "let out : Document =", "  r = n" ]) "{\"r\": 1}")
    , ("a constant with its type",                writes (ml [ "let n : Number = 1", "let out : Document =", "  r = n" ]) "{\"r\": 1}")
    , ("a function, its parameters untyped",      writes (ml [ "let f x y = x", "let out : Document =", "  r = f 1 2" ]) "{\"r\": 1}")
    , ("typed, with its result type",             writes (ml [ "let f (x : Number) : Number = x * 2", "let out : Document =", "  r = f 2" ]) "{\"r\": 4}")
    , ("a refinement given by its type's name",   writes (ml [ "refinement Big = Gt 10", "let ok (p : Refinement) (x : Value) = x ∈ p"
                                                             , "let out : Document =", "  r = filter [ 5 | 50 ] (asks Big)", "  s = ok Big 11" ])
                                                         "{\"r\": [50], \"s\": true}")
    , ("a type in ( ) beginning with a type's name is read as one", same "let r = f (Big)" "let r = f Big")
    , ("a built-in refinement given as a value",  writes (ml [ "let out : Document =", "  r = filter [ 1 | \"a\" | 2 ] (asks Number)" ]) "{\"r\": [1, 2]}")
    , ("an applied type, its argument a name bound", writes (ml [ "let above n = filter [ 1 | 5 ] (asks (Gt n))", "let out : Document =", "  r = above 2" ]) "{\"r\": [5]}")
    , ("a union, and a computed argument",        writes (ml [ "let ok (p : Refinement) (x : Value) = x ∈ p", "let out : Document ="
                                                             , "  r = ok (Number ∪ Text) \"a\"", "  s = ok (Gt (1 + 1)) 2" ]) "{\"r\": true, \"s\": false}")
    , ("a type given as a value is no data",      fails (ml [ "let out : Document =", "  r = Number" ]) ["has no JSON representation"])
    , ("nor a number",                            fails (ml [ "let f (x : Number) = x", "let out : Document =", "  r = f Number" ]) ["expectedRefinement = \"Number\", actualRefinement = \"Refinement\""])
    , ("an operator, defined and used",           writes (ml [ "infix left (<+>) above (+) below ( * )", "let (<+>) (a : Number) (b : Number) : Number = a + b"
                                                             , "let out : Document =", "  r = 1 <+> 2" ]) "{\"r\": 3}")
    , ("a constant bound to a fn, called",        writes (ml [ "let add_one = fn n => n + 1", "let out : Document =", "  r = add_one 2", "  s = map [ 1 | 2 ] add_one" ])
                                                         "{\"r\": 3, \"s\": [2, 3]}")
    , ("and to an operator",                      writes (ml [ "let plus = (+)", "let out : Document =", "  r = plus 1 2" ]) "{\"r\": 3}")
    , ("a constant plainly no function, called: stop", fails (ml [ "let n = 1", "let out : Document =", "  r = n 2" ]) ["IncorrectArity"])
    , ("one that might be, refused when called",  fails (ml [ "let n = 1 + 1", "let out : Document =", "  r = n 2" ]) ["not a function, so it cannot be called"])
    , ("its fn's arity, checked when called",     fails (ml [ "let add_one = fn n => n + 1", "let out : Document =", "  r = add_one 2 3" ]) ["IncorrectArity"])
    , ("a value's name with digits and '",        writes (ml [ "let a1' = 1", "let out : Document =", "  r = a1'" ]) "{\"r\": 1}")
    , ("a document, its type written",            writes (ml [ "let out : Document =", "  r = 1" ]) "{\"r\": 1}")
    , ("a doc, then the body",                    same (ml [ "let f x =", "  doc \"The same.\"", "  x" ]) (ml [ "let f x =", "  doc prose | The same.", "  x" ]))
    , ("a doc kept with its function",            writes (ml [ "let f x =", "  doc \"d\"", "  x", "let out : Document =", "  r = f 1" ]) "{\"r\": 1}")

      -- refinement: a type alone, or a set-builder; on its line or below with a doc
    , ("a refinement, a type alone",              writes (ml [ "refinement Big = Gt 10", "let out : Document =", "  r = 11 ∈ Big" ]) "{\"r\": true}")
    , ("below, with its doc",                     same (ml [ "refinement Big =", "  doc \"Big.\"", "  Gt 10" ]) (ml [ "refinement Big =", "  doc prose | Big.", "  Gt 10" ]))
    , ("a set-builder",                           writes (ml [ "refinement Small = <n ∈ Number : n < 10>", "let out : Document =", "  r = 4 ∈ Small", "  s = 12 ∈ Small" ])
                                                         "{\"r\": true, \"s\": false}")
    , ("its condition ending in ( )",             writes (ml [ "refinement Two = <r ∈ Number : not (r == 2)>", "let out : Document =", "  r = 3 ∈ Two", "  s = 2 ∈ Two" ])
                                                         "{\"r\": true, \"s\": false}")
    , ("with in for ∈",                           same "refinement Small = <n in Number : n < 10>" "refinement Small = <n ∈ Number : n < 10>")
    , ("a refinement given an argument",          writes (ml [ "refinement Above (m : Number) = Gt m", "let out : Document =", "  r = 3 ∈ Above 2" ]) "{\"r\": true}")

      -- import, export, infix
    , ("an import, its functions qualified",      writes (ml [ "import std/text", "let out : Document =", "  r = text/length \"abc\"" ]) "{\"r\": 3}")
    , ("an import under another name",            writes (ml [ "import std/text as t", "let out : Document =", "  r = t/length \"abc\"" ]) "{\"r\": 3}")
    , ("an export, its names aligned",            same (ml [ "export a", "       b", "let a = 1", "let b = 2" ]) (ml [ "export a", "       b", "let a = 1", "let b = 2" ]))
    , ("an export of an operator and a type",     same (ml [ "export (<+>)", "       Big", "infix left (<+>)", "let (<+>) a b = a", "refinement Big = Gt 10" ])
                                                       (ml [ "export (<+>)", "       Big", "infix left (<+>)", "let (<+>) a b = a", "refinement Big = Gt 10" ]))
    , ("an export of an import's name, re-exported", writes (ml [ "import std/text", "export join_with", "       text/upper_case"
                                                                , "let join_with (xs : Array Text) = xs", "let out : Document =", "  r = join_with [ \"a\" ]" ])
                                                            "{\"r\": [\"a\"]}")
    , ("a definition twice: stop",                fails (ml [ "let a = 1", "let a = 2", "let out : Document =", "  r = a" ]) ["defined more than once"])
    ]


-- Expressions: application, operators, threading, fn, case, ranges, assertions
expressions :: Group
expressions = Group "ML parser: expressions"
    [ -- Numbers: digits, a fraction and an exponent, e or E, its sign optional
      ("a number with an exponent",               writes (ml [ "let out : Document =", "  a = 1e3", "  b = 2.5e-3", "  c = 1E+2" ])
                                                         "{\"a\": 1000, \"b\": 0.0025, \"c\": 100}")
    , ("an exponent with no digits is refused",   refused "line 1, col 9" "unexpected \\\"1e\\\"" "let n = 1e")
      -- Application and grouping
    , ("a space applies, every argument given",   writes (ml [ "let f a b = a - b", "let out : Document =", "  r = f 5 2" ]) "{\"r\": 3}")
    , ("parentheses group an argument",           writes (ml [ "let f a = a * 2", "let out : Document =", "  r = f (f 2)" ]) "{\"r\": 8}")
    , ("* before +",                              writes (ml [ "let out : Document =", "  r = 1 + 2 * 3" ]) "{\"r\": 7}")
    , ("parentheses before *",                    writes (ml [ "let out : Document =", "  r = (1 + 2) * 3" ]) "{\"r\": 9}")
    , ("arithmetic, as it is parenthesised",      same "let n = 1 + 2 * 3 - 4" "let n = (1 + (2 * 3)) - 4")
    , ("++ looser than + and a call",             same "let t = \"a\" ++ to_string (1 + 2)" "let t = \"a\" ++ (to_string (1 + 2))")
    , ("comparisons, then and, then or",          same "let ok (x : Number) = x == 1 or x < 2 and not true" "let ok (x : Number) = (x == 1) or ((x < 2) and (not true))")
    , ("∈ and :: among and and ==",               same "let b = 1 ∈ Number and (\"u\" :: Uri) == \"u\"" "let b = (1 ∈ Number) and ((\"u\" :: Uri) == \"u\")")
    , ("a snake_case name, defined and called",   writes (ml [ "let to_text (n : Number) : Text = to_string n", "let out : Document =", "  r = to_text 1" ]) "{\"r\": \"1\"}")
    , ("a where inside an expression",            writes (ml [ "let f a b = a - b", "let out : Document =", "  r = f (a + b where a = 5; b = 2) 3" ]) "{\"r\": 4}")
    , ("a record below a name, its argument",     writes (ml [ "let wrapped (r : Record) = (inner = r)", "let out : Document =", "  w = wrapped", "        a = 1", "        b = 2" ])
                                                         "{\"w\": {\"inner\": {\"a\": 1, \"b\": 2}}}")
    , ("- and + left to right",                   writes (ml [ "let out : Document =", "  r = 10 - 3 - 2" ]) "{\"r\": 5}")
    , ("a comparison after arithmetic",           writes (ml [ "let out : Document =", "  r = 1 + 1 == 2" ]) "{\"r\": true}")
    , ("and before or",                           writes (ml [ "let out : Document =", "  r = false and true or true" ]) "{\"r\": true}")
    , ("++ joins texts",                          writes (ml [ "let out : Document =", "  r = \"a\" ++ \"b\" ++ \"c\"" ]) "{\"r\": \"abc\"}")
    , ("an operator called before its operands",  writes (ml [ "let out : Document =", "  r = (+) 1 2", "  s = (++) \"a\" \"b\"" ])
                                                         "{\"r\": 3, \"s\": \"ab\"}")
    , ("an operator as a value",                  writes (ml [ "let out : Document =", "  r = fold [ 1 | 2 | 3 ] 0 (+)" ]) "{\"r\": 6}")
    , ("( * ), spaced, no comment",               writes (ml [ "let out : Document =", "  r = fold [ 2 | 3 ] 1 ( * )" ]) "{\"r\": 6}")

      -- Threading and with
    , ("|> gives its value first",                writes (ml [ "import std/array", "let out : Document =", "  r = [ 1 | 2 | 3 ] |> array/length" ]) "{\"r\": 3}")
    , ("|> to a call, its value first",           writes (ml [ "let f a b = a - b", "let out : Document =", "  r = 5 |> f 2" ]) "{\"r\": 3}")
    , ("with adds a pair",                        writes (ml [ "let out : Document =", "  r = (a = 1) with b = 2" ]) "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("|> threads, a with among its steps",      writes (ml [ "let f r = r", "let out : Document =", "  r = (a = 1) |> f with b = 2" ]) "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("with, again and again",                   writes (ml [ "let out : Document =", "  r = (a = 1) with b = 2 with c = 3" ]) "{\"r\": {\"a\": 1, \"b\": 2, \"c\": 3}}")

      -- fn
    , ("fn of one parameter",                     writes (ml [ "let out : Document =", "  r = map [ 1 | 2 ] (fn n => n * 2)" ]) "{\"r\": [2, 4]}")
    , ("fn of two",                               writes (ml [ "let out : Document =", "  r = fold [ 1 | 2 ] 0 (fn sum n => sum + n)" ]) "{\"r\": 3}")
    , ("fn, its parameter typed",                 writes (ml [ "let out : Document =", "  r = map [ 1 ] (fn (n : Number) => n + 1)" ]) "{\"r\": [2]}")
    , ("λ is kept for λx. e, refused pointing to fn", refused "line 2, col 25" "write it fn x => x + 1"
                                                       (ml [ "let out : Document =", "  r = fold [ 1 | 2 ] 0 (λ sum (n : Number) => sum + n)" ]))
    , ("λ joined to a name names nothing, kept for λx. e", refused "line 2, col 7" "begins with \\955"
                                                       (ml [ "let out : Document =", "  r = λx", "  where λx = 1" ]))
    , ("λ names no value, as fn does not",        refused "line 1, col 5" "unexpected '\\955'" (ml [ "let λ x = x" ]))

      -- case
    , ("a case in a block, its branches below",   writes (ml [ "let out : Document =", "  r = 3", "        | Gt 2 = \"big\"", "        | otherwise = \"small\"" ]) "{\"r\": \"big\"}")
    , ("a case in parentheses, on its line",      writes (ml [ "let out : Document =", "  r = (3 | Gt 2 = \"big\" | otherwise = \"small\")" ]) "{\"r\": \"big\"}")
    , ("a case as a function's body",             writes (ml [ "let size n =", "  n", "    | Gt 2 = \"big\"", "    | otherwise = \"small\"", "let out : Document =", "  r = size 1" ])
                                                         "{\"r\": \"small\"}")
    , ("a type heads a branch, asked",            writes (ml [ "let kind (x : Value) : Text =", "  x", "    | Text      = \"text\"", "    | otherwise = \"other\""
                                                             , "let out : Document =", "  a = kind \"s\"", "  b = kind 1" ]) "{\"a\": \"text\", \"b\": \"other\"}")
    , ("a case in ( ), its branches down the page", same (ml [ "let name (x : Number) =", "  (x | 1 = \"one\"", "     | 2 = \"two\"", "     | otherwise = \"other\") :: Line" ])
                                                         "let name (x : Number) = (x | 1 = \"one\" | 2 = \"two\" | otherwise = \"other\") :: Line")
    , ("a value heads a branch",                  writes (ml [ "let out : Document =", "  r = 2", "        | 1 = \"one\"", "        | 2 = \"two\"", "        | otherwise = \"many\"" ]) "{\"r\": \"two\"}")
    , ("a binder heads a branch",                 writes (ml [ "let out : Document =", "  r = 2", "        | Number ∩ ?n = n + 1", "        | otherwise = 0" ]) "{\"r\": 3}")
    , ("an array pattern, its rest",              writes (ml [ "let out : Document =", "  r = [ 1 | 2 | 3 ]", "        | [ ?h | ?..t ] = t", "        | otherwise = [ ]" ]) "{\"r\": [2, 3]}")
    , ("an element matched by a literal",         writes (ml [ "let out : Document =", "  a = [ 2 + 4 | 3 ] | [ 6 | ?x ] = x", "                    | otherwise = 0"
                                                             , "  b = [ 1 | 2 ] | [ 6 | ?x ] = x", "                | otherwise = 0" ]) "{\"a\": 3, \"b\": 0}")
    , ("and by an array pattern",                 writes (ml [ "let out : Document =", "  r = [ [ 1 | 5 ] | 9 ] | [ [ 1 | ?y ] | ?..rest ] = y", "                        | otherwise = 0" ]) "{\"r\": 5}")
    , ("a pattern of literals alone, exactly",    writes (ml [ "let out : Document ="
                                                             , "  d = [ \"a\" | true ] | [ \"a\" | true ] = 1", "                       | otherwise = 0"
                                                             , "  e = [ \"a\" | false ] | [ \"a\" | true ] = 1", "                        | otherwise = 0"
                                                             , "  f = [ ] | [ ] = \"none\"", "          | otherwise = \"some\"" ])
                                                         "{\"d\": 1, \"e\": 0, \"f\": \"none\"}")
    , ("a record type with a binder",             writes (ml [ "let out : Document =", "  r = (a = 1)", "        | Record a ↦ ?v .. = v", "        | otherwise = 0" ]) "{\"r\": 1}")
    , ("a case asserted, its type around it",     writes (ml [ "let out : Document =", "  r = (2 | Number = \"n\" | otherwise = \"o\") :: Text" ]) "{\"r\": \"n\"}")

      -- Ranges, assertions, questions
    , ("a range",                                 writes (ml [ "let out : Document =", "  r = [1 .. 3]" ]) "{\"r\": [1, 2, 3]}")
    , ("its ends any expressions, unspaced",      writes (ml [ "let out : Document =", "  r = [2..1 + 2]" ]) "{\"r\": [2, 3]}")
    , ("an assertion",                            writes (ml [ "let out : Document =", "  r = 1 :: Number" ]) "{\"r\": 1}")
    , ("an assertion refused",                    fails (ml [ "let out : Document =", "  r = 1 :: Text" ]) ["RefinementFailed"])
    , ("∈ asks",                                  writes (ml [ "let out : Document =", "  r = 1 ∈ Number", "  s = 1 in Text" ]) "{\"r\": true, \"s\": false}")

      -- Spacing never changes an operator's reading: - is always a subtraction, and -- an operator
    , ("a minus however spaced",                  same "let f (a : Number) (b : Number) = [ a-b | a -b | a- b ]"
                                                       "let f (a : Number) (b : Number) = [ a - b | a - b | a - b ]")
    , ("after a call, from the call",             same "let f (x : Number) = x\nlet g = f 5 -2" "let f (x : Number) = x\nlet g = (f 5) - 2")
    , ("-- is an operator, not a comment",        fails (ml [ "let out : Document =", "  r = 1 -- 2" ]) ["--"])
    ]


-- Records and arrays: keys, block and inline records, include, arrays across and down the page
recordsAndArrays :: Group
recordsAndArrays = Group "ML parser: records and arrays"
    [ ("keys of every form",                      writes (ml [ "let out : Document =", "  _label = 1", "  @id    = 2", "  sitter-null = 3", "  ex:prop = 4" ])
                                                         "{\"_label\": 1, \"@id\": 2, \"sitter-null\": 3, \"ex:prop\": 4}")
    , ("a record on one line",                    writes (ml [ "let out : Document =", "  r = (a = 1; b = 2)" ]) "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("a key with @ begins the next pair",       writes (ml [ "let out : Document =", "  r = (a = 1; @id = 2; _b = 3)" ]) "{\"r\": {\"a\": 1, \"@id\": 2, \"_b\": 3}}")
    , ("= ends a value: a key = begins the next", writes (ml [ "let f x = x", "let out : Document =", "  r = (a = f 1; b = 2)" ]) "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("include in a block",                      writes (ml [ "let base = (a = 1)", "let out : Document =", "  include base", "  b = 2" ]) "{\"a\": 1, \"b\": 2}")
    , ("include on one line",                     writes (ml [ "let base = (a = 1)", "let out : Document =", "  r = (include base; b = 2)" ]) "{\"r\": {\"a\": 1, \"b\": 2}}")
    , ("a written pair wins over an include",     writes (ml [ "let base = (a = 1)", "let out : Document =", "  include base", "  a = 2" ]) "{\"a\": 2}")

      -- Arrays
    , ("elements between bars",                   writes (ml [ "let out : Document =", "  r = [ 1 | \"a\" | true ]" ]) "{\"r\": [1, \"a\", true]}")
    , ("a run of literals",                       writes (ml [ "let out : Document =", "  r = [ 1 2 3 ]" ]) "{\"r\": [1, 2, 3]}")
    , ("the empty array",                         writes (ml [ "let out : Document =", "  r = [ ]" ]) "{\"r\": []}")
    , ("arrays in arrays",                        writes (ml [ "let out : Document =", "  r = [ [ 1 | 2 ] | [ ] ]" ]) "{\"r\": [[1, 2], []]}")
    , ("pairs alone, one record",                 writes (ml [ "let out : Document =", "  r = [ a = 1", "        b = 2 ]" ]) "{\"r\": [{\"a\": 1, \"b\": 2}]}")
    , ("records down the page, between ---",      writes (ml [ "let out : Document =", "  r = [ a = 1", "        b = 2", "        ---", "        a = 3 ]" ])
                                                         "{\"r\": [{\"a\": 1, \"b\": 2}, {\"a\": 3}]}")
    , ("calls between ---, down the page",        same (ml [ "let xs =", "  [ f 1", "    ---", "    f 2 ]" ]) "let xs = [ f 1 | f 2 ]")
    , ("an assertion's type ends at the next key", writes (ml [ "let out : Document =", "  r = (id = \"https://e.org/x\" :: Uri; type = \"Type\")" ])
                                                          "{\"r\": {\"id\": \"https://e.org/x\", \"type\": \"Type\"}}")
    , ("a block on one line, ; between, no ( )",  writes (ml [ "let r = a = 1; b = 2", "let out : Document =", "  x = r" ]) "{\"x\": {\"a\": 1, \"b\": 2}}")
    , ("a record nested on its line, in ( )",     writes (ml [ "let r = x = (a = 1; b = 2); c = 3", "let out : Document =", "  y = r" ])
                                                         "{\"y\": {\"x\": {\"a\": 1, \"b\": 2}, \"c\": 3}}")
    , ("; within a record, | between records",    writes (ml [ "let out : Document =", "  r = [ a = 1; b = 2 | c = 3 ]" ]) "{\"r\": [{\"a\": 1, \"b\": 2}, {\"c\": 3}]}")
    , ("a where's bindings on one line",          writes (ml [ "let out : Document =", "  r = x + y", "  where x = 1; y = 2" ]) "{\"r\": 3}")
    , ("pairs between bars, a record each",       writes (ml [ "let out : Document =", "  r = [key = 1 | key2 = 2]" ]) "{\"r\": [{\"key\": 1}, {\"key2\": 2}]}")
    , ("a bar down the page, the next record",    writes (ml [ "let out : Document =", "  r = [ a = 1", "        b = 2", "      | c = 3 ]" ])
                                                         "{\"r\": [{\"a\": 1, \"b\": 2}, {\"c\": 3}]}")
    , ("a case in brackets, in ( )",              writes (ml [ "let out : Document =", "  r = [ a = (2 | 2 = \"two\" | otherwise = \"other\") | b = 3 ]" ])
                                                         "{\"r\": [{\"a\": \"two\"}, {\"b\": 3}]}")
    , ("records across, between |",               writes (ml [ "let out : Document =", "  r = [ (a = 1) | (a = 2) ]" ]) "{\"r\": [{\"a\": 1}, {\"a\": 2}]}")
    , ("elements down the page, a bar beginning each", same (ml [ "let r =", "  [ 1", "    | 2", "    | 3 ]" ]) "let r = [ 1 | 2 | 3 ]")
    , ("empty :: Array",                          writes (ml [ "let out : Document =", "  r = empty :: Array" ]) "{\"r\": []}")
    , ("empty :: Record",                         writes (ml [ "let out : Document =", "  r = empty :: Record" ]) "{\"r\": {}}")
    ]


-- Types: atoms, applied types, record types, binders, the set operators, variables, names
types :: Group
types = Group "ML parser: types"
    [ ("the kinds",                               writes (ml [ "let out : Document =", "  a = 1 ∈ Number", "  b = \"x\" ∈ Text", "  c = true ∈ Boolean"
                                                             , "  d = [ ] ∈ Array", "  e = (k = 1) ∈ Record" ])
                                                         "{\"a\": true, \"b\": true, \"c\": true, \"d\": true, \"e\": true}")
    , ("an applied type",                         writes (ml [ "let out : Document =", "  r = [ \"a\" ] ∈ Array Text" ]) "{\"r\": true}")
    , ("a relation's value",                      writes (ml [ "let out : Document =", "  r = 5 ∈ Gt 3" ]) "{\"r\": true}")
    , ("a value computed",                        writes (ml [ "let out : Document =", "  r = 5 ∈ Gt (2 + 2)" ]) "{\"r\": true}")
    , ("singletons: a text, a number, a boolean", writes (ml [ "let out : Document =", "  a = \"x\" ∈ \"x\"", "  b = 3 ∈ 3", "  c = true ∈ true" ])
                                                         "{\"a\": true, \"b\": true, \"c\": true}")
    , ("∪ ∩ ∖",                                   writes (ml [ "let out : Document =", "  a = 1 ∈ Number ∪ Text", "  b = 3 ∈ Gt 1 ∩ Lt 5", "  c = 3 ∈ Number ∖ 3" ])
                                                         "{\"a\": true, \"b\": true, \"c\": false}")
    , ("a closed record type",                    writes (ml [ "let out : Document =", "  a = (k = 1) ∈ Record k ↦ Number", "  b = (k = 1; l = 2) ∈ Record k ↦ Number" ])
                                                         "{\"a\": true, \"b\": false}")
    , ("an open one, ..",                         writes (ml [ "let out : Document =", "  r = (k = 1; l = 2) ∈ Record k ↦ Number .." ]) "{\"r\": true}")
    , ("a maplet written |->, ↦ in ASCII",        same "let f (r : Record a |-> Number ..) = r" "let f (r : Record a ↦ Number ..) = r")
    , ("a maplet written -> is refused at it",    refused "line 1, col 21" "-> is no sign in a type" "let f (r : Record a -> Number ..) = r")
    , ("and so below a maplet written ↦",         refused "line 3, col 14" "-> is no sign in a type"
                                                          (ml [ "let f (r : Record", "           a ↦ Number", "           b -> Text ..) = r" ]))
    , ("and |> slipped for |->",                  refused "line 1, col 21" "|> gives a value to a function"
                                                          "let f (r : Record a |> Number ..) = r")
    , ("maplets written ↦ down the page",         same (ml [ "let f (r : Record", "           a ↦ Number", "           b |-> Text ..) = r" ])
                                                       "let f (r : Record a ↦ Number; b ↦ Text ..) = r")
    , ("a record type down the page",             same (ml [ "let f (r : Record", "           a ↦ Number", "           b ↦ Text ..) = r" ])
                                                       "let f (r : Record a ↦ Number; b ↦ Text ..) = r")
    , ("Has a key",                               writes (ml [ "let out : Document =", "  r = (_label = \"x\") ∈ Has _label" ]) "{\"r\": true}")
    , ("a binder in a parameter's type",          writes (ml [ "let f (r : Record a ↦ (?n : Number) ..) = n", "let out : Document =", "  r = f (a = 4)" ]) "{\"r\": 4}")
    , ("a type variable, Latin or Greek",         writes (ml [ "let f (x : a) : a = x", "let g (x : α) : α = x", "let out : Document =", "  r = f 1", "  s = g 2" ])
                                                         "{\"r\": 1, \"s\": 2}")
    , ("a qualified type",                        writes (ml [ "let out : Document =", "  r = \"Amsterdam\" ∈ text/Contains \"dam\"" ]) "{\"r\": true}")
    , ("a type's name in Big-Kebab-Case",         writes (ml [ "refinement Non-Empty-Text = <t ∈ Text : t != \"\">", "let out : Document =", "  r = \"a\" ∈ Non-Empty-Text" ])
                                                         "{\"r\": true}")
    , ("a type applied, then met",                same "let f (xs : Array Text ∩ Array Line) = xs" "let f (xs : (Array Text) ∩ (Array Line)) = xs")
    , ("a result's type runs to the body's =",    writes (ml [ "let same (xs : Array a) : Array a = xs", "let out : Document =", "  r = same [ 1 ]" ]) "{\"r\": [1]}")
    , ("a relation met with a refinement",        writes (ml [ "refinement Small = Lt 10", "let f (x : Small ∩ Gt 3) = x", "let out : Document =", "  r = f 5" ]) "{\"r\": 5}")
    , ("a refinement's arguments after its subject", writes (ml [ "refinement Sized (n : Natural) = <xs ∈ Array : xs ∈ Size n>", "let out : Document ="
                                                                , "  r = [ 1 | 2 ] ∈ Sized 2", "  s = [ 1 ] ∈ Sized 2" ]) "{\"r\": true, \"s\": false}")
    , ("a type as a refinement's argument",       writes (ml [ "refinement Vector (p : Refinement) (n : Natural) = Array p ∩ Size n", "let out : Document ="
                                                             , "  r = [ 1 | 2 ] ∈ Vector Number 2", "  s = [ \"a\" ] ∈ Vector Number 1" ]) "{\"r\": true, \"s\": false}")
    , ("a record type's maplets one a line, a doc first", writes (ml [ "refinement Named =", "  doc \"A name.\"", "  Record type    ↦ \"Name\""
                                                                     , "         content ↦ Line", "         ..", "let out : Document ="
                                                                     , "  r = (type = \"Name\"; content = \"x\") ∈ Named" ]) "{\"r\": true}")
    , ("a binder in a set-builder's record type", writes (ml [ "import std/text", "refinement Aat-Term =", "  <t ∈ Record id   ↦ (?i : Uri)"
                                                             , "              type ↦ \"Type\" ..", "     : text/starts_with i \"http://vocab.getty.edu/aat/\">"
                                                             , "let out : Document =", "  r = (id = \"http://vocab.getty.edu/aat/300033618\"; type = \"Type\") ∈ Aat-Term" ])
                                                         "{\"r\": true}")
    , ("parentheses group a type",                writes (ml [ "let out : Document =", "  r = [ 1 ] ∈ Array (Number ∪ Text)" ]) "{\"r\": true}")
    ]


-- Texts: escapes, and prose, folded
texts :: Group
texts = Group "ML parser: texts and prose"
    [ ("escapes",                                 writes (ml [ "let out : Document =", "  r = \"a\\nb\\tc\\rd\\\"e\\\\f\"" ]) "{\"r\": \"a\\nb\\tc\\rd\\\"e\\\\f\"}")
    , ("a code point",                            writes (ml [ "let out : Document =", "  r = \"\\u{41}\"" ]) "{\"r\": \"A\"}")
    , ("prose, its lines joined by a space",      writes (ml [ "let out : Document =", "  r = prose | one", "            | two" ]) "{\"r\": \"one two\"}")
    , ("a bare bar, a paragraph's break",         writes (ml [ "let out : Document =", "  r = prose | one", "            |", "            | two" ]) "{\"r\": \"one\\n\\ntwo\"}")
    , ("prose raw: quotes and comments are text", writes (ml [ "let out : Document =", "  r = prose | \"quoted\" (* kept *)" ]) "{\"r\": \"\\\"quoted\\\" (* kept *)\"}")
    , ("prose, and the next pair at its column",  writes (ml [ "let out : Document =", "  r = prose | one", "            | two", "  s = 1" ]) "{\"r\": \"one two\", \"s\": 1}")
    , ("prose as an argument",                    writes (ml [ "let f t = t", "let out : Document =", "  r = f prose | one", "              | two" ]) "{\"r\": \"one two\"}")
    ]


-- What the parser refuses, where, and in its words
refusals :: Group
refusals = Group "ML parser: what is refused, where"
    [ ("a literal applied",                       refused "line 1, col 9" "A literal is never applied" "let n = 1 2")
    , ("two operators of no order, at the second", refused "line 1, col 27" "no order between them" "let t (a : Text) = a ++ b + c")
    , ("a comparison chained, at the second",     refused "line 1, col 17" "does not chain" "let b x = 1 < x < 3")
    , ("an unknown escape, the escapes listed",   refused "line 1, col 12" "expecting an escape" "let t = \"a\\qb\"")
    , ("a text never closed",                     refused "line 2, col 1" "unexpected end of input" (ml [ "let t = \"open" ]))
    , ("a parenthesis never closed",              refused "line 2, col 1" "unexpected end of input" (ml [ "let n = (1 + 2" ]))
    , ("its ) among what was expected",           refused "line 2, col 1" "')'" (ml [ "let n = (1 + 2" ]))
    , ("so without a line's end",                 refused "line 1, col 15" "')'" "let n = (1 + 2")
    , ("a bracket never closed",                  refused "line 2, col 1" "']'" (ml [ "let n = [ 1 | 2" ]))
    , ("a let without its =",                     refused "line 1, col 7" "unexpected '1'" "let n 1")
    , ("a let without a name",                    refused "line 1, col 5" "unexpected '='" "let = 1")
    , ("a bar with nothing after it",             refused "line 1, col 15" "unexpected ']'" "let n = [ 1 | ]")
    , ("a case branch without its =",             refused "line 3, col 17" "expecting '='" (ml [ "let n =", "  1", "    | otherwise 2" ]))
    , ("fn without =>",                           refused "line 2, col 1" "expecting \\\"=>\\\"" (ml [ "let f = fn x x" ]))
    , ("a pair without its value, at its =",      refused "line 2, col 5" "This = has no value after it" (ml [ "let r =", "  a =" ]))
    , ("so with the next pair below it",          refused "line 2, col 5" "This = has no value after it" (ml [ "let r =", "  a =", "  b = 2" ]))
    , ("an expression at the top level",          refused "line 1, col 1" "expecting \\\"export\\\", \\\"import\\\", \\\"infix\\\", \\\"let\\\", \\\"refinement\\\"" "1 + 2")
    , ("a type's part not capitalised",           refused "line 1, col 12" "'Aat-term' is no type's name" "let f (x : Aat-term) = x")
    , ("a value's name in a type's place",        refused "line 1, col 12" "expecting the refinement's name, a type's, in Big-Kebab-Case" "refinement big = Gt 10")
    , ("an export's names misaligned",            refused "line 2, col 3" "the lines of the block above it are at column 8" (ml [ "export a", "  b", "let a = 1", "let b = 2" ]))
    , ("an import path with an empty part",       refused "line 1, col 9" "unexpected '/'" "import a//b")
    , ("a token left mid-line, at its place",     refused "line 1, col 11" "unexpected ')'" "let a = 1 )")
    , ("a case without otherwise",                fails (ml [ "let out : Document =", "  r = 3", "        | Gt 2 = \"big\"" ]) ["otherwise"])
    ]


-- The words of the forms to come, reserved: no name may be one, where it is bound or used; a key,
-- being data, may, and so may a longer name holding one
reservedWords :: Group
reservedWords = Group "ML parser: the words reserved for the forms to come"
    [ ("a function named the",                    refused "line 1, col 5" "'the' is reserved for the form to come, the T" "let the = 1")
    , ("a parameter named members",               refused "line 1, col 7" "'members' is reserved for the form to come, the plural of the" "let f members = 1")
    , ("or typed",                                refused "line 1, col 8" "'members' is reserved" "let f (members : Array) = 1")
    , ("a where binding named absurd",            refused "line 3, col 9" "'absurd' is reserved for the form to come, absurd, the branch no value reaches" (ml [ "let r =", "  x", "  where absurd = 1", "        x = 2" ]))
    , ("a binder named establish",                refused "line 1, col 23" "'establish' is reserved" "let f (r : Record k ↦ ?establish ..) = 1")
    , ("a fn's parameter named admitted",         refused "line 1, col 23" "'admitted' is reserved" "let f = map [ 1 ] (fn admitted => 1)")
    , ("or typed",                                refused "line 1, col 24" "'admitted' is reserved" "let f = map [ 1 ] (fn (admitted : Number) => 1)")
    , ("a function named doctest",                refused "line 1, col 5" "'doctest' is reserved" "let doctest = 1")
    , ("or subset, pointing arrays to theirs",    refused "line 1, col 5" "for arrays, array/subset" "let subset = 1")
    , ("or negate",                               refused "line 1, col 5" "'negate' is reserved" "let negate = 1")
    , ("or rec, for let rec and refinement rec",  refused "line 1, col 5" "'rec' is reserved for the form to come, let rec" "let rec = 1")
    , ("a name suggested in its place",           refused "line 1, col 5" "name it otherwise, group_members" "let members g = g")
    , ("a key may be one",                        writes (ml [ "let f (r : Record members ↦ ?m ..) = m", "let out : Document =", "  the = 1", "  r = f (members = 2)", "  s = (members = 1) ∈ Has members" ])
                                                         "{\"the\": 1, \"r\": 2, \"s\": true}")
    , ("as may a longer name",                    writes (ml [ "let the_one = 1", "let out : Document =", "  r = the_one" ]) "{\"r\": 1}")
    ]

-- The built-in refinements' names, and those the design adds, kept as the words are: a module's
-- refinement takes none
reservedTypes :: Group
reservedTypes = Group "ML parser: the built-in refinements' names, and those to come"
    [ ("a refinement named Text",                 refused "line 1, col 12"
                                                      "'Text' is a built-in refinement: name the refinement otherwise"
                                                      "refinement Text = Number")
    , ("or Date",                                 refused "line 1, col 12" "'Date' is a built-in refinement"
                                                      "refinement Date = Text")
    , ("or Document",                             refused "line 1, col 12" "'Document' is a built-in refinement"
                                                      "refinement Document = Record")
    , ("or a relation's, Gt",                     refused "line 1, col 12" "'Gt' is a built-in refinement"
                                                      "refinement Gt (n : Number) = Number")
    , ("or Size",                                 refused "line 1, col 12" "'Size' is a built-in refinement"
                                                      "refinement Size = Array")
    , ("a name to come, Union",                   refused "line 1, col 12"
                                                      "'Union' is reserved for the built-in refinement to come"
                                                      "refinement Union = Number")
    , ("or Code-Point",                           refused "line 1, col 12"
                                                      "'Code-Point' is reserved for the built-in refinement to come"
                                                      "refinement Code-Point = Text")
    , ("or Some",                                 refused "line 1, col 12" "'Some' is reserved"
                                                      "refinement Some = Array")
    , ("or Shape",                                refused "line 1, col 12" "'Shape' is reserved"
                                                      "refinement Shape = Record")
    , ("or Finite",                               refused "line 1, col 12" "'Finite' is reserved"
                                                      "refinement Finite = Number")
    , ("or Module",                               refused "line 1, col 12" "'Module' is reserved"
                                                      "refinement Module = Record")
    , ("a longer name is free",                   writes (ml [ "refinement Text-Like ="
                                                             , "  doc \"A text, by another name.\""
                                                             , "  Text"
                                                             , "let out : Document ="
                                                             , "  a = \"a\" ∈ Text-Like" ]) "{\"a\": true}")
    , ("as is a std refinement's, Vector",        writes (ml [ "refinement Vector (b : Refinement) (n : Natural) ="
                                                             , "  doc \"Arrays of exactly n, each a b.\""
                                                             , "  Array b ∩ Size n"
                                                             , "let out : Document ="
                                                             , "  a = [ 1 ] ∈ Vector Number 1" ]) "{\"a\": true}")
    ]

-- The signs of the operators to come, kept as the words are: a program may define none as its own
-- operator, nor declare one's order. A refusal's text is matched without the sign, which show
-- escapes.
reservedSigns :: Group
reservedSigns = Group "ML parser: the signs reserved for the operators to come"
    [ ("an operator defined as ⊕",                refused "line 1, col 6"
                                                      "a record overridden, with: name the operator otherwise"
                                                      "let (⊕) (r : Record) (s : Record) : Record = r")
    , ("or ⊔",                                    refused "line 1, col 6" "records joined, adjoin" "let (⊔) r s = r")
    , ("or ⊎",                                    refused "line 1, col 6" "records joined where no key is shared"
                                                      "let (⊎) r s = r")
    , ("or ⊢",                                    refused "line 1, col 6" "a statement established, establish"
                                                      "let (⊢) a b = a")
    , ("or ⊆",                                    refused "line 1, col 6" "a type within another, subset"
                                                      "let (⊆) a b = a")
    , ("or ~",                                    refused "line 1, col 6" "a number negated, negate" "let (~) a b = a")
    , ("or ⋃",                                    refused "line 1, col 6" "the union of an array of types"
                                                      "let (⋃) a b = a")
    , ("or ⋂",                                    refused "line 1, col 6" "the intersection of an array of types"
                                                      "let (⋂) a b = a")
    , ("or ∀",                                    refused "line 1, col 6"
                                                      "every member satisfying a condition, forall"
                                                      "let (∀) a b = a")
    , ("or ∃",                                    refused "line 1, col 6"
                                                      "some member satisfying a condition, exists"
                                                      "let (∃) a b = a")
    , ("¬ is free, Boolean not its word alone",   writes (ml [ "let (¬) (a : Number) (b : Number) : Number = a"
                                                             , "let out : Document ="
                                                             , "  r = 1 ¬ 2" ]) "{\"r\": 1}")
    , ("or .",                                    refused "line 1, col 6" "a binder's end" "let (.) f g = f")
    , ("an operator holding a . is free",         writes (ml [ "let (<.>) (a : Number) (b : Number) : Number = a"
                                                             , "infix left (<.>) below (+)"
                                                             , "let out : Document ="
                                                             , "  r = 1 <.> 2" ]) "{\"r\": 1}")
    , ("refused at the sign, spaces around it",   refused "line 1, col 7" "a record overridden, with"
                                                      "let ( ⊕ ) r s = r")
    , ("an infix line declaring one",             refused "line 2, col 13" "a record overridden, with"
                                                      (ml [ "let (<+>) a b = a", "infix left (⊕) below (+)" ]))
    , ("a longer operator holding one is free",   writes (ml [ "let (<⊕>) (a : Number) (b : Number) : Number = a"
                                                             , "infix left (<⊕>) below (+)"
                                                             , "let out : Document ="
                                                             , "  r = 1 <⊕> 2" ]) "{\"r\": 1}")
    , ("as is one beginning with ~",              writes (ml [ "let (~>) (a : Number) (b : Number) : Number = b"
                                                             , "infix left (~>) below (+)"
                                                             , "let out : Document ="
                                                             , "  r = 1 ~> 2" ]) "{\"r\": 2}")
    ]


-- Two ML programs, read and made canonical, the same tree without positions
same :: Text -> Text -> Property
same one other = withTests 1 . property $
    case (canonicalModule <$> readML "one.ouro" one, canonicalModule <$> readML "other.ouro" other) of
        (Right a, Right b) -> erased a === erased b
        (Left err, _)      -> annotate ("first: " <> show err) >> failure
        (_, Left err)      -> annotate ("second: " <> show err) >> failure

-- A program compiled for its document out, and its JSON
writes :: Text -> Text -> Property
writes source expected = withTests 1 . property $
    case compile "parser.ouro" "out" source of
        CompilationSuccess _ ast  -> squash (TL.toStrict (toJSON defaultOptions ast)) === squash expected
        CompilationFailure _ errs -> annotateShow errs >> failure

-- A program refused when compiled, its errors mentioning each text
fails :: Text -> [Text] -> Property
fails source messages = withTests 1 . property $
    case compile "parser.ouro" "out" source of
        CompilationFailure _ errs -> do
                                     annotateShow errs
                                     assert (all (\m -> any (T.isInfixOf m . T.pack . show) errs) messages)
        CompilationSuccess _ ast  -> annotateShow ast >> failure

-- A program refused as it is read, at a place, with a message saying what is wrong
refused :: Text -> Text -> Text -> Property
refused place message source = withTests 1 . property $
    case readML "parser.ouro" source of
        Left err -> do
                    annotateShow err
                    assert (place `T.isInfixOf` T.pack (show err) && message `T.isInfixOf` T.pack (show err))
        Right _  -> annotate "read" >> failure

-- An ML module read as the compiler reads one: parsed, then its operator chains grouped by the
-- built-ins' order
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
