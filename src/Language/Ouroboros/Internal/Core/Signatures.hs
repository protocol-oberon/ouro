{-# LANGUAGE OverloadedStrings #-}

{-|
Description : The built-ins' declared signatures, and the refusals no type states yet
Stability   : internal
-}
module Language.Ouroboros.Internal.Core.Signatures
( Refusal (..)
, Signature (..)
, builtinArity
, builtinSignatures
, relationRule
) where

import qualified Data.Map                               as Map
import           Data.Text                              (Text)
import           Language.Ouroboros.Internal.Core.Names (operatorSign, valueName)
import           Language.Ouroboros.Internal.Core.Type  (Refinement (..), Type (..))


-- Signature.
--
-- A built-in's signature, as an Ouro function's is written: each parameter by its name and its
-- type, and the type of its result. The arguments are checked against the parameters' types
-- where the built-in is called; the result is not, its type being tested for every built-in
-- instead. The hint is what a call with the wrong number of arguments is told.
--
-- Its refusals are the rules on its arguments no type states yet, each the built-in's to report:
-- given arguments of its parameters' types, it refuses exactly when one of them is broken, and
-- otherwise its result is of its result type. As types come to state a rule (the number tower a
-- whole number, a dependent signature a slice's bounds), the rule moves into the signature.
--
-- A relation is a refinement of its first parameter, the subject, given the rest: a built-in
-- that answers yes or no about its subject, (gt x 1600), and so a set, (gt 1600), in a type. It
-- keeps the rule it states, the doc a failure reports.
data Signature = Signature
    { signatureParams   :: [(Text, Type)]
    , signatureResult   :: Type
    , signatureHint     :: Text
    , signatureRefusals :: [Refusal]
    , signatureRelation :: Maybe Text
    }
    deriving (Show, Eq)


-- Refusal.
--
-- A rule on a built-in's arguments that no type states yet
data Refusal
    = DivisionByZero   -- A divisor of 0
    | NotWhole         -- A count or an index that is not a whole number, or a width below 0 or too large to count
    | OutsideText      -- A slice's start and end outside the text, or the end before the start
    | NotOneCharacter  -- A fill of other than one character
    | EmptyPart        -- A separator, or a part to replace, of no characters
    | UnequalLengths   -- Two arrays to pair of different lengths
    | NoElements       -- An empty array, which has no smallest, largest or intersection
    | Fraction         -- A fraction of a unit other than seconds, which a calendar cannot apply
    | NotFinite        -- An infinite number, or one that is not a number (NaN)
    | Negative         -- An amount below 0 of seconds, a duration being a length of time
    | BeforeYearZero   -- A shift that would move a date before the year 0, which a date cannot be written in
    | Uncomparable     -- A function among values to compare, which has no meaningful equality
    deriving (Show, Eq, Ord, Enum, Bounded)


-- builtinSignatures.
--
-- Every built-in Ouro can call, by its name in the primitive registry. A built-in Ouro cannot
-- write, as %range, is made only by the parser and has none.
builtinSignatures :: Map.Map Text Signature
builtinSignatures = Map.fromList $
       [ ("+", sig [("a", number), ("b", number)] number (operandHint "+"))
       , ("-", sig [("a", number), ("b", number)] number (operandHint "-"))
       , ("*", sig [("a", number), ("b", number)] number (operandHint "*"))
       , ("/", sig [("a", number), ("b", number)] number (operandHint "/") `refusing` [DivisionByZero])
       ]
    <> [ (op, sig [("a", number), ("b", number)] boolean (operandHint op) `relating` rule)
       | (op, rule) <- [ ("gt",  "A number greater than the one given.")
                       , ("geq", "A number no less than the one given.")
                       , ("lt",  "A number less than the one given.")
                       , ("leq", "A number no greater than the one given.") ] ]
    <> [ (op, sig [("a", data'), ("b", data')] boolean (operandHint op) `relating` rule)
       | (op, rule) <- [ ("eq",  "The value given, compared by value.")
                       , ("neq", "Any value but the one given, compared by value.") ] ]
    <> [ ("not", sig [("b", boolean)] boolean "not takes one Boolean: not b.") ]

    -- Texts and arrays, each operation its own kind's
    <> [ ("++", sig [("a", text), ("b", text)] text (operandHint "++"))
       , ("text/length", sig [("t", text)] natural
             "text/length takes one text: text/length \"Manet\".")
       , ("text/contains", sig [("t", text), ("part", text)] boolean
             "text/contains takes a text, then the part to look for: text/contains \"Amsterdam\" \"dam\"."
             `relating` "A text holding the part given.")
       , ("array/length", sig [("xs", array)] natural
             "array/length takes one array: array/length xs.")
       , ("array/contains", sig [("xs", ArrayOf data'), ("x", data')] boolean
             "array/contains takes an array, then the element to look for: array/contains xs 2."
             `relating` "An array holding the value given.")
       , ("record/eq-unordered", sig [("r", data' ∩ record), ("s", data' ∩ record)] boolean
             "record/eq_unordered takes two records: record/eq_unordered r s.")
       , ("record/distinct", sig [("xs", ArrayOf ((data' ∩ record) ∩ a))] (ArrayOf a)
             "record/distinct takes one array of records: record/distinct xs.")
       , ("record/union", sig [("xs", ArrayOf ((data' ∩ record) ∩ a)), ("ys", ArrayOf ((data' ∩ record) ∩ a))] (ArrayOf a)
             "record/union takes two arrays of records: record/union xs ys.")
       , ("record/adjoin", sig [("r", data' ∩ record), ("additions", data' ∩ record)] (data' ∩ record)
             "record/adjoin takes a record, then a record of the values to add: record/adjoin r (k = v).")
       , ("size", sig [("xs", array), ("n", natural)] boolean
             "size takes an array, then a length: size xs 3, or in a type Size 3."
             `relating` "An array of the length given.")
       , ("array/join", sig [("xs", array), ("ys", array)] array
             "array/join takes two arrays: array/join xs ys.")
       ]

    -- Arrays as sets, whose values are compared as eq compares, so each takes arrays of data, a
    -- function anywhere in them outside its domain. Those that give elements they were given
    -- conserve them: whatever refinements the elements share, the result's share, a
    <> [ ("union", sig [("xs", ArrayOf (data' ∩ a)), ("ys", ArrayOf (data' ∩ a))] (ArrayOf a)
             (setHint "array/union" "is every value of either" "array/unions"))
       , ("intersect", sig [("xs", ArrayOf (data' ∩ a)), ("ys", ArrayOf (data' ∩ a))] (ArrayOf a)
             (setHint "array/intersect" "is every value of both" "array/intersections"))
       , ("setminus", sig [("xs", ArrayOf (data' ∩ a)), ("ys", ArrayOf (data' ∩ a))] (ArrayOf a)
             (setHint "array/setminus" "is every value of the first that is not in the second" "array/setminus"))
       , ("subset", sig [("xs", ArrayOf data'), ("ys", ArrayOf data')] boolean
             (setHint "array/subset" "is true when every value of the first is in the second" "array/subset"))
       , ("distinct", sig [("xs", ArrayOf (data' ∩ a))] (ArrayOf a)
             "array/distinct takes one array: array/distinct [ 1 2 1 ].")
       , ("unions", sig [("sets", ArrayOf (ArrayOf data'))] (ArrayOf data')
             "array/unions takes one array of arrays: array/unions [ [ 1 ] | [ 2 3 ] ].")
       , ("intersections", sig [("sets", ArrayOf (ArrayOf data'))] (ArrayOf data')
             "array/intersections takes one array of arrays: array/intersections [ [ 1 2 ] | [ 2 3 ] ]."
             `refusing` [NoElements])
       , ("zip", sig [("xs", array), ("ys", array)] (ArrayOf array)
             "array/zip takes two arrays of one length: array/zip [ 1 2 ] [ \"a\" \"b\" ]."
             `refusing` [UnequalLengths])
       , ("min", sig [("xs", ArrayOf (number ∩ a))] a (extremeHint "min") `refusing` [NoElements])
       , ("max", sig [("xs", ArrayOf (number ∩ a))] a (extremeHint "max") `refusing` [NoElements])
       ]

    -- Dates and durations
    <> [ ("shift/forward", sig [("d", date), ("by", duration)] date
             "shift/forward takes a date, then the duration to move it on by: shift/forward d (days 1).")
       , ("shift/backward", sig [("d", date), ("by", duration)] date
             "shift/backward takes a date, then the duration to move it back by: shift/backward d (days 1)."
             `refusing` [BeforeYearZero])
       , ("shift/forward-through", sig [("d", date), ("by", duration)] date
             ( "shift/forward_through takes a date, then a duration: shift/forward_through d (days 1), "
            <> "the last second of the day after." ))
       , ("shift/backward-through", sig [("d", date), ("by", duration)] date
             ( "shift/backward_through takes a date, then a duration: shift/backward_through d (days 1), "
            <> "the first second of the day before." )
             `refusing` [BeforeYearZero])
       , ("duration/add", sig [("a", duration), ("b", duration)] duration
             "duration/add takes two durations: duration/add (days 1) (hours 2).")
       , ("date/before", sig [("a", date), ("b", date)] boolean
             "date/before takes two dates: date/before a b, true when a comes before b."
             `relating` "A date before the one given.")
       , ("date/after", sig [("a", date), ("b", date)] boolean
             "date/after takes two dates: date/after a b, true when a comes after b."
             `relating` "A date after the one given.")
       ]
    <> [ (unit, sig [("n", natural)] duration (unit <> " takes one natural number: " <> unit <> " 2."))
       | unit <- ["years", "months", "days", "hours", "minutes"] ]
    <> [ ("seconds", sig [("n", number)] duration "seconds takes one number: seconds 2." `refusing` [NotFinite, Negative]) ]

    -- Texts
    <> [ ("to-string", sig [("x", text ∪ number ∪ boolean)] text
             "to_string takes one value: to_string 42."
             `refusing` [NotFinite])
       , ("split", sig [("s", text), ("separator", text)] (ArrayOf text)
             "text/split takes a text, then the separator: text/split \"a, b\" \", \"."
             `refusing` [EmptyPart])
       , ("upper-case", sig [("s", text)] text
             "text/upper_case takes one text: text/upper_case s.")
       , ("lower-case", sig [("s", text)] text
             "text/lower_case takes one text: text/lower_case s.")
       , ("trim", sig [("s", text)] text
             "text/trim takes one text: text/trim s.")
       , ("starts-with", sig [("s", text), ("prefix", text)] boolean
             "text/starts_with takes a text, then the prefix: text/starts_with s \"lob:\".")
       , ("ends-with", sig [("s", text), ("suffix", text)] boolean
             "text/ends_with takes a text, then the suffix: text/ends_with s \".jpg\".")
       , ("slice", sig [("s", text), ("start", integer), ("end", integer)] text
             "text/slice takes a text, a start and an end: text/slice \"C-0042\" 2 6."
             `refusing` [OutsideText])
       , ("pad-start", sig [("s", text), ("width", natural), ("fill", text)] text
             "text/pad_start takes a text, a width and one character: text/pad_start \"42\" 4 \"0\"."
             `refusing` [NotOneCharacter])
       , ("replace-all", sig [("s", text), ("old", text), ("new", text)] text
             "text/replace_all takes a text, what to replace and what with: text/replace_all s \"-\" \" \"."
             `refusing` [EmptyPart])
       ]


-- builtinArity.
--
-- How many arguments each built-in takes, as every built-in takes a fixed number, and the
-- hint for a call with another number, read off its signature. The static analysis checks a
-- call written with a built-in's name against it, wherever the call is written; a handler
-- reports a call made through a value, as in (map xs f), with the same hint.
builtinArity :: Map.Map Text (Int, Text)
builtinArity = Map.map (\s -> (length (signatureParams s), signatureHint s)) builtinSignatures


-- The hint for an operator given any number of operands but two, as ML writes it: between its
-- operands, and as a value in parentheses
operandHint :: Text -> Text
operandHint op =
    valueName op <> " takes two operands, a " <> operatorSign op <> " b. For more, fold them: fold [a | b | c] start "
    <> valueName op <> "."

-- The hint for min or max given any number of arguments but one
extremeHint :: Text -> Text
extremeHint name =
    name <> " xs takes one array of numbers, " <> name <> " [ 3.72 3.36 ]. "
    <> "Several numbers are written as one array, " <> name <> " [ a | b | c ]."

-- The hint for a set operation given any number of Arrays but two, pointing to the operation
-- over an Array of sets, where there is one
setHint :: Text -> Text -> Text -> Text
setHint name meaning many =
    name <> " takes two arrays: " <> name <> " [ 1 2 ] [ 2 3 ] " <> meaning <> "." <> manySets
    where
    manySets = case many == name of
                   True  -> ""
                   False -> " For more, " <> many <> " takes one array of them: " <> many <> " [ a | b | c ]."


-- A signature with no refusals, and one with these
sig :: [(Text, Type)] -> Type -> Text -> Signature
sig params result hint = Signature params result hint [] Nothing

refusing :: Signature -> [Refusal] -> Signature
refusing s refusals = s { signatureRefusals = refusals }

relating :: Signature -> Text -> Signature
relating s rule = s { signatureRelation = Just rule }


-- The rule a built-in relation states, by its name; Nothing for a procedure, or no built-in
relationRule :: Text -> Maybe Text
relationRule name = Map.lookup name builtinSignatures >>= signatureRelation


-- The type variable a signature that conserves writes, a: whatever refinements the elements
-- given share, the result shares
a :: Type
a = Named (RDefined "a")

infixr 6 ∩
(∩) :: Type -> Type -> Type
(∩) = Inter


-- The built-in refinements a signature names, and ∪ as a signature writes it
number, integer, natural, text, boolean, array, record, date, duration, data' :: Type
number   = Named RNumber
integer  = Named RInteger
natural  = Named RNatural
text     = Named RText
boolean  = Named RBoolean
array    = Named RArray
record   = Named RRecord
date     = Named RDate
duration = Named RDuration
data'    = Named RData

infixr 5 ∪
(∪) :: Type -> Type -> Type
(∪) = Union
