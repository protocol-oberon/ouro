{-# LANGUAGE GADTs #-}

{-|
Description : The built-in refinement a value has, and a value named as prose names it
Stability   : internal
-}
module Language.Ouroboros.Internal.Types.Builtin where

import           Data.Maybe                                  (isJust)
import           Data.Text                                   (Text)
import qualified Data.Text                                   as T
import qualified Language.Ouroboros.Internal.Core.Json       as I
import qualified Language.Ouroboros.Internal.Core.Module     as M
import           Language.Ouroboros.Internal.Core.Names      (typeName)
import           Language.Ouroboros.Internal.Core.Signatures (relationRule)
import qualified Language.Ouroboros.Internal.Core.Type       as R
import           Language.Ouroboros.Internal.Core.Value      (Expr (..))
import qualified Language.Ouroboros.Internal.Core.Value      as L


-- The built-in refinement a value has, written as ML Ouro writes the type, for messages: "Text",
-- "Record". A value with no built-in refinement, such as null or a Duration, is described instead.
refinementOf :: Expr -> Text
refinementOf value = case kindWord value of
    described | any (`T.isPrefixOf` described) ["a ", "an "] || described == "null" -> described
    kind                                                                         -> typeName kind

-- The kind a value is of in a word, lowercase, as prose names it: text, record, a blank node
kindWord :: Expr -> Text
kindWord =
    \case
     Primitive p
         -> case p of
                I.String    _    -> "text"
                I.Number    _    -> "number"
                I.Boolean   _    -> "boolean"
                I.URI       _    -> "uri"
                I.Date      _    -> "date"
                I.Record    _    -> "record"
                I.Array     _    -> "array"
                I.Null           -> "null"
                I.BlankNode _    -> "a blank node"
     Record      _          -> "record"
     Array       _          -> "array"
     FunctionClosure _ kind _ _ _ _
         -> case kind of
                M.Procedure  -> "procedure"
                M.Refinement -> "refinement"
     PrimitiveOp name _
         | isJust (relationRule name) -> "refinement"
         | otherwise                  -> "procedure"
     TypeValue   _          -> "refinement"
     EvalError   _          -> "an error"


-- A value as a reader would name it, with its article: "an array", "a record", "a uri". A
-- description that has its own article already, "a blank node", is kept as it is.
aValue :: Expr -> Text
aValue value = case kindWord value of
    described | any (`T.isPrefixOf` described) ["a ", "an "] -> described
    vowel     | T.take 1 vowel `elem` ["a", "e", "i", "o"]   -> "an " <> vowel
    kind                                                       -> "a " <> kind


-- The built-in refinement a value is of, its kind, as data: what an error's code says was given.
-- Nothing for what has no kind of its own, a duration, an attribute pair or an error.
kindOf :: Expr -> Maybe R.Refinement
kindOf =
    \case
     Primitive p
         -> case p of
                I.String    _    -> Just R.RText
                I.Number    _    -> Just R.RNumber
                I.Boolean   _    -> Just R.RBoolean
                I.URI       _    -> Just R.RUri
                I.Date      _    -> Just R.RDate
                I.Record    _    -> Just R.RRecord
                I.Array     _    -> Just R.RArray
                I.Null           -> Nothing
                I.BlankNode _    -> Nothing
     Record      _          -> Just R.RRecord
     Array       _          -> Just R.RArray
     FunctionClosure _ kind _ _ _ _
         -> case kind of
                M.Procedure  -> Just R.RProcedure
                M.Refinement -> Just R.RRefinement
     PrimitiveOp name _
         | isJust (relationRule name) -> Just R.RRefinement
         | otherwise                  -> Just R.RProcedure
     TypeValue   _          -> Just R.RRefinement
     EvalError   _          -> Nothing


-- The built-in refinements as the tree they form, each with what it holds or an example of it,
-- each node's set within its parent's. The tree a message draws, and grows with the language.
data Node = Node R.Refinement Text [Node]

builtIns :: Node
builtIns =
    Node R.RValue "every value Ouro has"
        [ Node R.RText "\"Spring\", \"\""
              [ Node R.RLine "no line break anywhere"
                    [ Node R.RUri  "\"https://linked.art/example/1\"" []
                    , Node R.RDate "\"1642-01-01T00:00:00Z\""         []
                    , Node R.RDuration "\"P19D\", \"PT3H\""           []
                    ]
              ]
        , Node R.RNumber  "1, 2.5"
              [ Node R.RInteger "-1, 0, 42: whole, finite"
                    [ Node R.RNatural "0, 1, 2: whole, from 0" [] ]
              ]
        , Node R.RBoolean "true, false" []
        , Node R.RSequence "the containers, holding any value"
              [ Node R.RRecord "(k = v), empty :: Record" []
              , Node R.RArray  "[1 2 3], [ ]" []
              ]
        , Node R.RProcedure  "what is called: let with parameters, fn, the built-ins" []
        , Node R.RRefinement "named regions of values: refinement"                  []
        ]


-- The regions that cross the kinds, each with what it holds, drawn below the tree: data, what
-- can be written, the one a document asks of its values
regions :: [(R.Refinement, Text)]
regions = [ (R.RData, "text ∪ number ∪ boolean ∪ sequences of data") ]


-- Every built-in refinement, the tree read top to bottom, then the regions
builtInRefinements :: [R.Refinement]
builtInRefinements = go builtIns <> map fst regions
    where
    go (Node refinement _ children) = refinement : concatMap go children


-- The tree drawn for a value outside a built-in refinement, the refinement required and the
-- value's own kind marked, so that a reader sees where each sits. Only a branch that leads to a
-- mark is opened; any other is one row, written with … after its name, so the tree shows what
-- matters and no more. Nothing when the two are kinds of data side by side, a string required
-- and a number given, where the lines saying what was required and given already say all the
-- tree would.
refinementTree :: R.Refinement -> Expr -> Maybe Text
refinementTree required value = case (required `elem` sideBySide, (`elem` sideBySide) <$> given) of
    (True, Just True) -> Nothing
    _otherwise        -> Just ( "Ouro's built-in refinements, each within the one above it:\n\n"
                             <> T.intercalate "\n" (draw "" "" builtIns <> ("" : map region regions)) )

    where
    given = kindOf value

    -- The kinds a value can be of that a reader tells apart from the lines alone
    sideBySide = [R.RText, R.RNumber, R.RBoolean, R.RRecord, R.RArray]

    -- A region's row, below the tree
    region (refinement, what) = row (typeName (R.renderRefinement refinement)) what refinement

    -- A node's row, then, if a mark lies below it, its children's, each under the branch that
    -- leads to it; otherwise the node alone, … saying it holds more
    draw here below (Node refinement what children) = case any leadsToMark children of
        True  -> row (here <> typeName (R.renderRefinement refinement)) what refinement
                 : concat (zipWith (child below (length children)) [1 :: Int ..] children)
        False -> [row (here <> typeName (R.renderRefinement refinement) <> folded children) what refinement]

    folded = \case
        []     -> ""
        _below -> " …"

    leadsToMark (Node refinement _ children) = marked refinement || any leadsToMark children

    marked refinement = Just refinement == Just required || Just refinement == given

    child below count i node = case i == count of
        True  -> draw (below <> "└── ") (below <> "    ") node
        False -> draw (below <> "├── ") (below <> "│   ") node

    -- Indented by two spaces, so that it is printed as it is drawn
    row name what refinement = T.stripEnd ("  " <> T.justifyLeft 26 ' ' name <> T.justifyLeft 52 ' ' what <> mark refinement)

    mark refinement = case (Just refinement == Just required, Just refinement == given) of
        (True, _)      -> "◀ required"
        (False, True)  -> "◀ given"
        (False, False) -> ""


-- Whether a value is of a built-in kind, a refinement checked by the value's shape alone:
-- value, everything; sequence, a record or an array, whatever it holds; and function, a
-- procedure or a refinement, a closure by the kind it keeps and a built-in a procedure. data,
-- a region and no kind, is checked through: a text, a number or a boolean, or a sequence whose
-- every value is data. Any other refinement is no kind.
hasKind :: R.Refinement -> Expr -> Bool
hasKind refinement value = case (refinement, value) of
    (R.RValue,      _)                                       -> True
    (R.RData,       _) | isData value                        -> True
    (R.RSequence,   _) | isJust (L.asRecord value)           -> True
    (R.RSequence,   _) | isJust (L.asArray value)            -> True
    (R.RText,       Primitive (I.String _))                  -> True
    (R.RNumber,     Primitive (I.Number _))                  -> True
    (R.RBoolean,    Primitive (I.Boolean _))                 -> True
    (R.RRecord,     _) | isJust (L.asRecord value)           -> True
    (R.RArray,      _) | isJust (L.asArray value)            -> True
    (R.RFunction,   FunctionClosure {})                      -> True
    (R.RFunction,   PrimitiveOp {})                          -> True
    (R.RProcedure,  FunctionClosure _ M.Procedure _ _ _ _)   -> True
    (R.RProcedure,  PrimitiveOp name _)                      -> not (isJust (relationRule name))
    (R.RRefinement, FunctionClosure _ M.Refinement _ _ _ _)  -> True
    (R.RRefinement, PrimitiveOp name _)                      -> isJust (relationRule name)
    (R.RFunction,   TypeValue _)                             -> True
    (R.RRefinement, TypeValue _)                             -> True
    _notOfTheKind                                           -> False

    where
    -- A record or an array whose every value is data, however deep; or a primitive, which is
    -- written already, a text, a number or a boolean, a frozen record or array, but no null and
    -- no blank node
    isData = \case
        Record pairs            -> all (isData . snd) pairs
        Array items             -> all isData items
        Primitive I.Null        -> False
        Primitive (I.BlankNode _) -> False
        Primitive _             -> True
        _notData                -> False
