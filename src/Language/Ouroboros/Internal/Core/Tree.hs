
{-|
Description : The source as written, each node at its position
Stability   : internal
-}
module Language.Ouroboros.Internal.Core.Tree where

import           Data.Text                                    (Text)
import qualified Data.Text                                    as T
import           Language.Ouroboros.Internal.Core.Requirement (Role)
import           Language.Ouroboros.Internal.Core.Type        (Openness (..), Place (..), Refinement (RValue),
                                                               Singleton (..), Type (..), refinementNamed)
import           Text.Megaparsec                              (SourcePos)


-- The source as written, untyped, each node at its position. Canon rewrites it, the analysis
-- checks it, and the engine evaluates it into the core Expr. The specification says what it means.
data Expr
    = Symbol      SourcePos Text            -- a name: a variable, a function, a special form's head
    | Literal     SourcePos LiteralValue    -- a string, number or boolean, or an empty array or record
    | Asserted    SourcePos Type Expr       -- <x ⊢ p>, (⊢ x p), and the old spelling: x, asserted to be in p
    | Required    SourcePos Type Role Expr  -- a signature's requirement in its role, made at a call, never written
    | TypeValue   SourcePos Type            -- a type given as a value, asks Number, a refinement's
                                            -- argument; its names those of where it is written
    | Hole        SourcePos Text            -- ?, ?name or ?..name in a case pattern
    | Form        SourcePos [Expr]          -- (...): records, arrays, special forms and calls alike
    | Chain       SourcePos Expr [(Operator, Expr)]
                                            -- a + b * c: operands and operators in turn, as ML writes
                                            -- them, not yet grouped; the grouping pass makes them
                                            -- forms, so no pass after it meets one
    deriving (Show, Eq)

-- An operator in a chain, where it is written, in the compiler's spelling: eq for ==
data Operator = Operator SourcePos Text
    deriving (Show, Eq)


-- A literal as written: a scalar, or the old hash-marked empty array and record, until they
-- retire for (make array) and (make record)
data LiteralValue
    = Str  Text
    | Num  Double
    | Bool Bool
    | EmptyArr
    | EmptyRec
    deriving (Show, Eq)


-- A type as it is written: a refinement's name, ∪ ∩ of two types or more, ∖ of two, prefix or infix,
-- (array p), or (record :k p …). Infix is still (%infix a op b ...) where the parser reads a
-- binder, before Canon runs; its shape is the parser's to check, so a chain is folded left as
-- the infix pass folds one. (array p) and (record :k p …) are read only here, in a type
-- position, so they never meet (array a b) or a record, the values. A record type's key
-- written twice is given back at its second pair, and (record) is the set record. Anything
-- else is not a type, and is given back for its caller to report or leave.
readType :: Expr -> Either Expr Type
readType = \case
    -- A refinement's name: a built-in, or one defined in Ouro
    Symbol _ name
        -> Right (Named (refinementNamed name))

    -- (array p): the arrays whose every element is in p
    Form _ [Symbol _ "array", element]
        -> ArrayOf <$> readType element

    -- (record <k ↦ p> …), and the old (record :k p …): the records with at least these keys,
    -- each read as a type, no key twice
    Form _ (Symbol _ "record" : written)
        -> RecordOf Open <$> (traverse keyed written >>= distinct)

    -- (%closed (record …)): ML's record type without .., the records with exactly these keys.
    -- The % keeps it from being written in the Lisp, whose record types are open.
    Form _ [Symbol _ "%closed", Form _ (Symbol _ "record" : written)]
        -> RecordOf Closed <$> (traverse keyed written >>= distinct)

    -- <k ↦ p>, (at k p) once infix is read: a record whose value at k is in p, or, with a
    -- position, an array whose element there is
    Form _ [Symbol _ "at", place, written]
        -> At <$> placeOf place <*> readType written

    -- (has k): the records with the key, whatever its value
    Form _ [Symbol _ "has", Symbol _ key]
        -> Right (RecordOf Open [(key, Named RValue)])

    -- A text, a number or a boolean written in a type: that one value, its singleton
    Literal _ (Str s)  -> Right (Is (IsText s))
    Literal _ (Num n)  -> Right (Is (IsNumber n))
    Literal _ (Bool b) -> Right (Is (IsBoolean b))

    -- ?x: any value, named x where the type is checked; ? alone names nothing. A rest hole,
    -- ?..x, is no type
    Hole pos hole
        | "?.." `T.isPrefixOf` hole -> Left (Hole pos hole)
        | otherwise                 -> Right (binder hole (Named RValue))

    -- <?x ⊢ p>, (assert ?x p) once infix is read: a value in p, named x
    Form _ [Symbol _ "assert", Hole pos hole, written]
        | not ("?.." `T.isPrefixOf` hole)
        -> binder hole <$> readType written
        | otherwise
        -> Left (Hole pos hole)

    -- A value asserted where a type takes one, Gt (3 :: Number): its singleton met with the type
    -- asserted, the one value if it is in that type, and nothing if not
    Form _ [Symbol _ "assert", value, written]
        -> Inter <$> readType value <*> readType written

    -- ∪ and ∩ of two types or more, associative, so one set however many are written, folded
    -- right so the first is asked first; ∖ of two, which no chain of means without a convention.
    -- By their names as the infix pass writes them.
    Form _ (Symbol _ op : a : b : more)
        | Just combine <- setOperation op
        , null more || op /= "setminus"
        -> foldr1 combine <$> traverse readType (a : b : more)

    -- An infix chain the parser has not yet handed to Canon, folded left
    Form pos (Symbol _ "%infix" : first : rest)
        -> readType (foldl (\acc (op, operand) -> Form pos [op, acc, operand]) first (pairs rest))

    -- (gt 1600), (size (gt 0)): a relation given all but its subject, each argument read as a
    -- type, a value as its singleton, a boolean's as any other's. A form headed by a type's own
    -- word is that word's, malformed, and one headed by a name Canon writes, %attr among them,
    -- is no relation.
    Form _ (Symbol _ name : args@(_ : _))
        | name `notElem` typeWords, not ("%" `T.isPrefixOf` name)
        -> Applied name <$> traverse readType args

    -- Anything else is not a type
    other
        -> Left other

    where
    -- The heads a type is written with, and the forms that make or bind a value, which a value
    -- computed in a type waits for: no relation is named so
    typeWords = [ "array", "record", "at", "has", "assert", "in", "union", "intersect", "setminus", "%infix"
                , "make", "fn", "let", "case", "with", "image", "map", "filter", "fold" ]

    setOperation = \case
        "union"     -> Just Union
        "intersect" -> Just Inter
        "setminus"  -> Just Minus
        _notOne     -> Nothing

    pairs = \case
        op : operand : more -> (op, operand) : pairs more
        _rest               -> []

    -- A record type's maplet type, <k ↦ p>, or its old pair, :k p, as the parser reads it,
    -- (%attr "k" p): its type read, and its form kept, so that a key written twice is reported
    -- where it is. A position names no key of a record.
    keyed = \case
        pair@(Form _ [Symbol _ "%attr", Literal _ (Str key), ty]) -> (\t -> (key, t, pair)) <$> readType ty
        pair@(Form _ [Symbol _ "at", Symbol _ key, ty])         -> (\t -> (key, t, pair)) <$> readType ty
        Form pos (Symbol _ "%infix" : first : rest)               -> keyed (foldl (\acc (op, operand) -> Form pos [op, acc, operand]) first (pairs rest))
        other                                                     -> Left other

    -- A place: a key, written as a name, or a whole number, a position
    placeOf = \case
        Symbol _ key                       -> Right (KeyAt key)
        Literal _ (Num n)
            | n >= 0, n == fromInteger (round n) -> Right (PositionAt (round n))
        other                              -> Left other

    -- A hole's name without its ?: none for ? alone, which names nothing and binds nothing
    binder hole ty = case T.dropWhile (== '?') hole of
        ""   -> ty
        name -> Bind name ty

    -- No key written twice: the second is given back
    distinct = go []
        where
        go _ [] = Right []
        go seen ((key, ty, pair) : rest)
            | key `elem` seen = Left pair
            | otherwise       = ((key, ty) :) <$> go (key : seen) rest


-- A function's parameter: its name, its type, if it has one, and the pattern it destructures
-- its argument with, if any, as in
--
--   (define/procedure node (<id ⊢ uri> type) ...)
--   (fn ((?slug ?label)) ...)
--
-- A pattern parameter's name cannot be written in Ouro ('%arg1', ...), so its argument
-- is only reached through the holes of its pattern.
data Param = Param
    { paramName    :: Text
    , paramType    :: Maybe (SourcePos, Type)
    , paramPattern :: Maybe Expr
    } deriving (Show, Eq)


-- Where an expression was written
exprPos :: Expr -> SourcePos
exprPos = \case
    Symbol    pos _     -> pos
    Literal   pos _     -> pos
    Asserted  pos _ _   -> pos
    Required  pos _ _ _ -> pos
    TypeValue pos _     -> pos
    Hole      pos _     -> pos
    Form      pos _     -> pos
    Chain     pos _ _   -> pos


-- A case branch head is a destructuring pattern when it is a record form, when a ? hole appears
-- anywhere inside it, or when it is an array pattern of literals alone; other forms are guards
isPatternForm :: Expr -> Bool
isPatternForm = \case
    Form _ elems -> any isAttrForm elems || any containsHole elems || all literalElement elems
    _notAForm    -> False
    where
    -- An array pattern of literals alone, [ "a" | true ] or [ ], each element matched by value
    literalElement = \case
        Literal _ _ -> True
        Form _ es   -> all literalElement es
        _other      -> False


-- Whether a ? hole appears anywhere inside
containsHole :: Expr -> Bool
containsHole = \case
    Hole     _ _       -> True
    Form     _ elems   -> any containsHole elems
    Asserted _ _ inner -> containsHole inner
    _leaf              -> False


-- Matches the parsed form of a :key value attribute pair
isAttrForm :: Expr -> Bool
isAttrForm = \case
    Form _ (Symbol _ "%attr" : _) -> True
    _notAnAttr                    -> False


-- The heads Canon writes for the forms it builds: %case for and and or, %let for a case's
-- guards, %inlay for with and %in for ∈. No Ouro source can spell them,
-- so no binding can capture code the source did not write (hygiene, as a Scheme macro's if
-- means the core if wherever it is expanded). Each is read as the form it names; any other
-- head is itself.
formName :: Text -> Text
formName = \case
    "%case"  -> "case"
    "%let"   -> "let"
    "%inlay" -> "inlay"
    "%in"    -> "in"
    name     -> name


-- A head that asks whether a value has a refinement: in, as Canon writes ∈, or satisfies, its
-- old name, until that is an error
asks :: Text -> Bool
asks name = formName name `elem` ["in", "satisfies"]
