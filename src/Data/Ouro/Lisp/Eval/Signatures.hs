{-# LANGUAGE OverloadedStrings #-}

module Data.Ouro.Lisp.Eval.Signatures
( Signature (..)
, builtinArity
, builtinSignatures
) where

import qualified Data.Map                  as Map
import           Data.Ouro.Refinement.Type (Refinement (..), Type (..))
import           Data.Text                 (Text)


-- Signature.
--
-- A built-in's signature, as an Ouro function's is written: each parameter by its name and its
-- type, and the type of its result. The arguments are checked against the parameters' types
-- where the built-in is called; the result is not, its type being tested for every built-in
-- instead. The hint is what a call with the wrong number of arguments is told.
data Signature = Signature
    { signatureParams :: [(Text, Type)]
    , signatureResult :: Type
    , signatureHint   :: Text
    }
    deriving (Show, Eq)


-- builtinSignatures.
--
-- Every built-in Ouro can call, by its name in the primitive registry. A built-in Ouro cannot
-- write, as %adjoin, is made only by Canon and has none. A rule no type states stays in the
-- built-in, an error where it is broken: legacy +'s pairs, zip's equal lengths, division by
-- zero, a slice's bounds, a whole number where a count or an index is taken (until the number
-- tower), a separator of at least one character.
--
-- legacy's built-ins and the old spellings of a shift, (+ d (days 1)), (- d (days 1)) and
-- (shift d (days -1)), take more than one kind, so their types are unions until 0.9.0.0.
builtinSignatures :: Map.Map Text Signature
builtinSignatures = Map.fromList $
       [ ("+", Signature [("a", legacySum), ("b", legacySum)] legacySum (operandHint "+"))
       , ("-", Signature [("a", number ∪ date), ("b", number ∪ text)] (number ∪ date) (operandHint "-"))
       ]
    <> [ (op, Signature [("a", number), ("b", number)] number (operandHint op)) | op <- ["*", "/"] ]
    <> [ (op, Signature [("a", number), ("b", number)] boolean (operandHint op)) | op <- ["gt", "geq", "lt", "leq"] ]
    <> [ (op, Signature [("a", data'), ("b", data')] boolean (operandHint op)) | op <- ["eq", "neq"] ]
    <> [ ("not", Signature [("b", boolean)] boolean "not takes one Boolean: (not b).") ]

    -- Texts and arrays, each operation its own kind's
    <> [ ("++", Signature [("a", text), ("b", text)] text (operandHint "++"))
       , ("text/length", Signature [("t", text)] number
             "text/length takes one text: (text/length \"Manet\").")
       , ("text/contains", Signature [("t", text), ("part", text)] boolean
             "text/contains takes a text, then the part to look for: (text/contains \"Amsterdam\" \"dam\").")
       , ("array/length", Signature [("xs", array)] number
             "array/length takes one array: (array/length xs).")
       , ("array/contains", Signature [("xs", array), ("x", data')] boolean
             "array/contains takes an array, then the element to look for: (array/contains xs 2).")
       , ("array/join", Signature [("xs", array), ("ys", array)] array
             "array/join takes two arrays: (array/join xs ys).")
       ]

    -- Arrays as sets
    <> [ ("union", Signature [("xs", array), ("ys", array)] array
             (setHint "union" "is every value of either" "unions"))
       , ("intersect", Signature [("xs", array), ("ys", array)] array
             (setHint "intersect" "is every value of both" "intersections"))
       , ("setminus", Signature [("xs", array), ("ys", array)] array
             (setHint "setminus" "is every value of the first that is not in the second" "setminus"))
       , ("subset", Signature [("xs", array), ("ys", array)] boolean
             (setHint "subset" "is true when every value of the first is in the second" "subset"))
       , ("distinct", Signature [("xs", array)] array
             "distinct takes one Array: (distinct (1 2 1)).")
       , ("unions", Signature [("sets", ArrayOf array)] array
             "unions takes one Array of Arrays: (unions ((1) (2 3))).")
       , ("intersections", Signature [("sets", ArrayOf array)] array
             "intersections takes one Array of Arrays: (intersections ((1 2) (2 3))).")
       , ("zip", Signature [("xs", array), ("ys", array)] (ArrayOf array)
             "zip takes two Arrays of one length: (zip (1 2) (\"a\" \"b\")).")
       , ("min", Signature [("xs", ArrayOf number)] number (extremeHint "min"))
       , ("max", Signature [("xs", ArrayOf number)] number (extremeHint "max"))
       ]

    -- legacy's, which take a text or an array
    <> [ ("len", Signature [("xs", text ∪ array)] number
             "len takes one Array or String: (len xs).")
       , ("contains", Signature [("xs", text ∪ array), ("x", data')] boolean
             "contains takes an Array or a String, then the value to look for: (contains (1 2 3) 2).")
       , ("join", Signature [("texts", ArrayOf text), ("separator", text)] text
             "join takes an Array of Strings, then the separator: (join (\"a\" \"b\") \", \").")
       ]

    -- Dates and durations
    <> [ ("shift", Signature [("d", date), ("by", text)] date
             "shift takes a date, then the duration to move it by: (shift d (days 1)), or (days -1) to move it back.")
       , ("shift/forward", Signature [("d", date), ("by", duration)] date
             "shift/forward takes a date, then the duration to move it on by: (shift/forward d (days 1)).")
       , ("shift/backward", Signature [("d", date), ("by", duration)] date
             "shift/backward takes a date, then the duration to move it back by: (shift/backward d (days 1)).")
       , ("shift/forward-through", Signature [("d", date), ("by", duration)] date
             ( "shift/forward-through takes a date, then a duration: (shift/forward-through d (days 1)), "
            <> "the last second of the day after." ))
       , ("shift/backward-through", Signature [("d", date), ("by", duration)] date
             ( "shift/backward-through takes a date, then a duration: (shift/backward-through d (days 1)), "
            <> "the first second of the day before." ))
       , ("duration/add", Signature [("a", duration), ("b", duration)] duration
             "duration/add takes two durations: (duration/add (days 1) (hours 2)).")
       , ("date/before", Signature [("a", date), ("b", date)] boolean
             "date/before takes two dates: (date/before a b), true when a comes before b.")
       , ("date/after", Signature [("a", date), ("b", date)] boolean
             "date/after takes two dates: (date/after a b), true when a comes after b.")
       ]
    <> [ (unit, Signature [("n", number)] duration (unit <> " takes one Number: (" <> unit <> " 2)."))
       | unit <- ["years", "months", "days", "hours", "minutes", "seconds"] ]

    -- Texts
    <> [ ("to-string", Signature [("x", text ∪ number ∪ boolean)] text
             "to-string takes one value: (to-string 42).")
       , ("split", Signature [("s", text), ("separator", text)] (ArrayOf text)
             "split takes a String, then the separator: (split \"a, b\" \", \").")
       , ("upper-case", Signature [("s", text)] text
             "upper-case takes one String: (upper-case s).")
       , ("lower-case", Signature [("s", text)] text
             "lower-case takes one String: (lower-case s).")
       , ("trim", Signature [("s", text)] text
             "trim takes one String: (trim s).")
       , ("starts-with", Signature [("s", text), ("prefix", text)] boolean
             "starts-with takes a String, then the prefix: (starts-with s \"lob:\").")
       , ("ends-with", Signature [("s", text), ("suffix", text)] boolean
             "ends-with takes a String, then the suffix: (ends-with s \".jpg\").")
       , ("slice", Signature [("s", text), ("start", number), ("end", number)] text
             "slice takes a String, a start and an end: (slice \"C-0042\" 2 6).")
       , ("pad-start", Signature [("s", text), ("width", number), ("fill", text)] text
             "pad-start takes a String, a width and one character: (pad-start \"42\" 4 \"0\").")
       , ("replace-all", Signature [("s", text), ("old", text), ("new", text)] text
             "replace-all takes a String, what to replace and what with: (replace-all s \"-\" \" \").")
       ]
    where
    -- legacy +: two numbers, two texts (a date and a duration among them) or two arrays
    legacySum = number ∪ text ∪ array


-- builtinArity.
--
-- How many arguments each built-in takes, as every built-in takes a fixed number, and the
-- hint for a call with another number, read off its signature. The static analysis checks a
-- call written with a built-in's name against it, wherever the call is written; a handler
-- reports a call made through a value, as in (map xs f), with the same hint.
builtinArity :: Map.Map Text (Int, Text)
builtinArity = Map.map (\s -> (length (signatureParams s), signatureHint s)) builtinSignatures


-- The hint for an operator given any number of operands but two
operandHint :: Text -> Text
operandHint op =
    op <> " takes two operands, (" <> op <> " a b). For more, fold them: (fold (a b c) start " <> op <> ")."

-- The hint for min or max given any number of arguments but one
extremeHint :: Text -> Text
extremeHint name =
    "(" <> name <> " xs) takes one Array of Numbers, (" <> name <> " (3.72 3.36)); "
    <> "several Numbers are written as one, (" <> name <> " (a b c))."

-- The hint for a set operation given any number of Arrays but two, pointing to the operation
-- over an Array of sets, where there is one
setHint :: Text -> Text -> Text -> Text
setHint name meaning many =
    name <> " takes two Arrays: (" <> name <> " (1 2) (2 3)) " <> meaning <> "." <> manySets
    where
    manySets = case many == name of
                   True  -> ""
                   False -> " For more, " <> many <> " takes one Array of them: (" <> many <> " (a b c))."


-- The built-in refinements a signature names, and ∪ as a signature writes it
number, text, boolean, array, date, duration, data' :: Type
number   = Named RNumber
text     = Named RText
boolean  = Named RBoolean
array    = Named RArray
date     = Named RDate
duration = Named RDuration
data'    = Named RData

infixr 5 ∪
(∪) :: Type -> Type -> Type
(∪) = Union
