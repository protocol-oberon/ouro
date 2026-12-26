{-|
Description : The type language: refinements by name, and the types built from them
Stability   : internal
-}
module Language.Ouroboros.Internal.Core.Type where

import           Data.Char                              (isDigit, isLower)
import qualified Data.Map.Strict                        as Map
import           Data.Text                              (Text)
import qualified Data.Text                              as T
import           GHC.Generics                           (Generic)
import           Language.Ouroboros.Internal.Core.Names (numberText, quoted, typeName, valueName)


-- A requirement, as a signature or an assertion writes it: a refinement by its name, or one
-- built from them with ∪ ∩ ∖, (array p) and (record :k p …)
data Type
    = Named    Refinement
    | Union    Type Type        -- (∪ a b): in a, or in b
    | Inter    Type Type        -- (∩ a b): in a and in b
    | Minus    Type Type        -- (∖ a b): in a and not in b
    | ArrayOf  Type             -- (array p): an array whose every element is in p
    | RecordOf Openness [(Text, Type)] -- a record with these keys, each in its type, and no other when
                                       -- closed: ML's Record k -> p, open as Record k -> p .., the Lisp's
                                       -- (record <k ↦ p> …), always open
    | At       Place Type       -- <k ↦ p>: a record whose value at k is in p, or an array whose element at i is
    | Bind     Text Type        -- ?x, or <?x ⊢ p>: a value in p, named x where the type is checked
    | Is       Singleton        -- "Person", 3, true: the one value written, as a value stands for its singleton
    | Applied  Text [Type]      -- (gt 1600), (size (gt 0)): a relation given all but its subject, each argument a type
    deriving (Show, Eq, Ord, Generic)


-- Whether a record type admits keys it does not list: open, at least its keys; closed, exactly
-- them. ML's is closed unless it says .., the stronger claim the default.
data Openness
    = Open
    | Closed
    deriving (Show, Eq, Ord, Generic)


-- A value written in a type: a text, a number or a boolean
data Singleton
    = IsText    Text
    | IsNumber  Double
    | IsBoolean Bool
    deriving (Show, Eq, Ord, Generic)


-- Where <k ↦ p> looks: a record's key, written, or an array's position, counted from 0
data Place
    = KeyAt      Text
    | PositionAt Int
    deriving (Show, Eq, Ord, Generic)


-- A refinement by its name: a built-in, or one defined in Ouro
data Refinement
    = RUri              -- the texts that parse as a URI
    | RDate             -- the texts that parse as a date
    | RText             -- the texts
    | RLine             -- the texts with no line break
    | RNumber           -- the numbers
    | RInteger          -- the whole numbers, finite: ℤ
    | RNatural          -- the whole numbers from 0: ℕ
    | RBoolean          -- true and false
    | RRecord           -- the records, the empty one included
    | RArray            -- the arrays, the empty one included
    | RSequence         -- the containers, a record or an array, holding any value
    | RFunction         -- procedures and refinements, a name warned of until 0.10.0.0
    | RValue            -- every value: the top of the lattice
    | RData             -- a region, what can be written to JSON-LD: texts, numbers, booleans, and
                        -- the sequences whose every value is data
    | RProcedure        -- what is called: define/procedure, fn, the built-ins
    | RRefinement       -- named regions of values, asked and asserted: define/refinement
    | RDuration         -- the texts that parse as an xsd:duration magnitude: "P19D"
    | RDefined Text     -- a refinement defined in Ouro, by its name as written: titled, people/titled
    deriving (Show, Eq, Ord, Generic)


-- A type variable's name, Lean's strict auto-bound rule one to one: a letter, lowercase or Greek,
-- then any of digits, subscripts, _ (the compiler's -) and ', a, α, a1, α₂, b'; never a word. It
-- is a variable only where nothing of its name is bound, a value or a refinement, so only a name
-- no refinement may take is one unbidden.
isTypeVariable :: Text -> Bool
isTypeVariable name = case T.unpack name of
    letter : suffix -> (isLower letter || greek letter) && all suffixed suffix
    []              -> False
    where
    -- Lean's isGreek, and its isSubScriptAlnum
    greek c     = '\x391' <= c && c <= '\x3dd'
    suffixed c  = isDigit c || subscript c || c `elem` ("_-'" :: String)
    subscript c = ('\x2080' <= c && c <= '\x209c') || ('\x1d62' <= c && c <= '\x1d6a') || c == '\x2c7c'


-- A type as it is checked at a boundary, where a type variable is value: met with a type, the
-- type alone, (∩ number a) number; alone, value. For a signature that names nothing of the
-- program, a built-in's, so that every name like a variable's is one.
eraseVariables :: Type -> Type
eraseVariables = \case
    Inter x y
        | variable x -> eraseVariables y
        | variable y -> eraseVariables x
        | otherwise  -> Inter (eraseVariables x) (eraseVariables y)
    Named (RDefined name)
        | isTypeVariable name -> Named RValue
    Union x y      -> Union (eraseVariables x) (eraseVariables y)
    Minus x y      -> Minus (eraseVariables x) (eraseVariables y)
    ArrayOf t      -> ArrayOf (eraseVariables t)
    RecordOf o pairs -> RecordOf o [ (k, eraseVariables t) | (k, t) <- pairs ]
    At place t     -> At place (eraseVariables t)
    Bind name t    -> Bind name (eraseVariables t)
    Applied n ts   -> Applied n (map eraseVariables ts)
    other          -> other
    where
    variable = \case
        Named (RDefined name) -> isTypeVariable name
        _notAVariable         -> False


-- What a declared type's variables are, read off a type asserted of a value it gave: one-way,
-- by what is written, never running a refinement. A variable reads the type at its place, a
-- (array a) against (array titled) reading a = titled; an intersection on either side is read
-- part by part; a refinement with no body unfolds to its signature, by the domain given, and one
-- with a body is seen through its domain. Two readings of one variable that differ read
-- nothing, as a wrong explanation is worse than none; so does a type nowhere read.
variablesRead :: (Text -> Bool) -> (Text -> [Type] -> Maybe Type) -> Type -> Type -> Maybe (Map.Map Text Type)
variablesRead isVariable domainOf declared asserted =
    case traverse agreed (Map.fromListWith (<>) [ (v, [t]) | (v, t) <- go [] declared asserted ]) of
        Just readings | not (Map.null readings) -> Just readings
        _noneOrTwo                              -> Nothing
    where
    agreed = \case
        t : more | all (== t) more -> Just t
        _differing                 -> Nothing

    go seen d t = case (d, t) of
        (Named (RDefined v), _) | isVariable v              -> [(v, t)]
        (_, Inter t1 t2)                                    -> go seen d t1 <> go seen d t2
        (Inter d1 d2, _)                                    -> go seen d1 t <> go seen d2 t
        (ArrayOf x, ArrayOf y)                              -> go seen x y
        (At p x, At q y) | p == q                           -> go seen x y
        (RecordOf _ ps, RecordOf _ qs)                      -> concat [ go seen x y | (k, x) <- ps, (k', y) <- qs
                                                                                  , k == k' ]
        (Named (RDefined n), _) | n `notElem` seen, Just dom <- domainOf n []
                                                            -> go (n : seen) dom t
        (Applied n args, _) | n `notElem` seen, Just dom <- domainOf n args
                                                            -> go (n : seen) dom t
        (_, Named (RDefined n)) | n `notElem` seen, Just dom <- domainOf n []
                                                            -> go (n : seen) d dom
        _unread                                             -> []


-- The refinement a name names, as :: and ∈ and a binder write it: a built-in by its word, any
-- other name one defined in Ouro. string, text's old name, is no longer one: it is unknown, and
-- its message names Text.
refinementNamed :: Text -> Refinement
refinementNamed = \case
    "text"       -> RText
    "line"       -> RLine
    "number"     -> RNumber
    "integer"    -> RInteger
    "natural"    -> RNatural
    "boolean"    -> RBoolean
    "record"     -> RRecord
    "array"      -> RArray
    "sequence"   -> RSequence
    "function"   -> RFunction
    "value"      -> RValue
    "data"       -> RData
    "procedure"  -> RProcedure
    "refinement" -> RRefinement
    "uri"        -> RUri
    "date"       -> RDate
    "duration"   -> RDuration
    name         -> RDefined name


-- A type as ML Ouro writes it, for the printer and every message, on one line: ∪ loosest, then ∩
-- and ∖, then application, Array Number, Gt 3; a chain of ∪, or of ∩, written as one, as it is one
-- set however it is grouped
renderType :: Type -> Text
renderType = typeAt 0
    where
    typeAt :: Int -> Type -> Text
    typeAt context t =
        let (level, text) = shown t
        in case level < context of
               True  -> "(" <> text <> ")"
               False -> text

    shown = \case
        Named refinement               -> (3, typeName (renderRefinement refinement))
        Union a b                      -> (0, T.intercalate " ∪ " (map (typeAt 1) (unions a <> unions b)))
        Inter a b                      -> (1, T.intercalate " ∩ " (map (typeAt 2) (inters a <> inters b)))
        Minus a b                      -> (1, typeAt 2 a <> " ∖ " <> typeAt 2 b)
        ArrayOf element                -> (2, "Array " <> typeAt 3 element)
        Applied name args              -> (2, typeName name <> foldMap ((" " <>) . typeAt 3) args)
        Is (IsText s)                  -> (3, quoted s)
        Is (IsNumber n)                -> (3, numberText n)
        Is (IsBoolean b)               -> (3, case b of
                                                  True  -> "true"
                                                  False -> "false")
        Bind name (Named RValue)       -> (3, "?" <> valueName name)
        Bind name narrower             -> (3, "(?" <> valueName name <> " : " <> typeAt 0 narrower <> ")")
        RecordOf Open []               -> (3, "Record")
        -- the empty record alone, which ML never writes as a type, Record being every record
        RecordOf Closed []             -> (3, "(* the record with no keys *)")
        RecordOf Open [(key, Named RValue)] -> (2, "Has " <> key)
        -- its maplets on one line, ; between them, as ML writes them
        RecordOf o maplets             -> (2, "Record " <> T.intercalate "; " [ key <> " -> " <> typeAt 3 x | (key, x) <- maplets ]
                                              <> case o of
                                                     Open   -> " .."
                                                     Closed -> "")
        At (KeyAt key) (Named RValue)  -> (2, "Has " <> key)
        At (KeyAt key) x               -> (2, "Record " <> key <> " -> " <> typeAt 3 x)
        -- a position has no spelling of its own until tuples
        At (PositionAt i) x            -> (3, "(* at position " <> T.pack (show i) <> ": " <> typeAt 0 x <> " *)")

    unions = \case
        Union a b -> unions a <> unions b
        other     -> [other]

    inters = \case
        Inter a b -> inters a <> inters b
        other     -> [other]


-- The names a type's binders give, where each names one value: under a maplet or a record
-- type, either side of ∩, and the left of ∖. Under ∪, (array p) or the right of ∖ a binder
-- would name no one value, and is a stray (see 'strayBinders').
binderNames :: Type -> [Text]
binderNames = \case
    Bind name t    -> name : binderNames t
    At _ t         -> binderNames t
    RecordOf _ ps  -> concatMap (binderNames . snd) ps
    Inter a b      -> binderNames a <> binderNames b
    Minus a _      -> binderNames a
    _namesNone     -> []

-- The binders written where they would name no one value: under ∪, either side of which may be
-- the one that holds; under (array p), each element; and the right of ∖, which never holds
strayBinders :: Type -> [Text]
strayBinders = \case
    Bind _ t       -> strayBinders t
    At _ t         -> strayBinders t
    RecordOf _ ps  -> concatMap (strayBinders . snd) ps
    Inter a b      -> strayBinders a <> strayBinders b
    Minus a b      -> strayBinders a <> everyBinder b
    Union a b      -> everyBinder a <> everyBinder b
    ArrayOf t      -> everyBinder t
    _namesNone     -> []
    where
    everyBinder t = binderNames t <> strayBinders t


-- The type a refinement names, given its arguments: its subject's type with each put in place,
-- (vector number 3) naming (∩ (array number) (size 3)). Given more or fewer than it takes, none.
instantiate :: [Text] -> Type -> [Type] -> Maybe Type
instantiate names subjectType args =
    case length names == length args of
        True  -> Just (substitute (Map.fromList (zip names args)) subjectType)
        False -> Nothing

-- The names a type writes where a type is, each a refinement defined in Ouro or an argument a
-- refinement is given: titled, p and n in (∩ (array p) (size n))
definedNames :: Type -> [Text]
definedNames = \case
    Named (RDefined name) -> [name]
    Union a b             -> definedNames a <> definedNames b
    Inter a b             -> definedNames a <> definedNames b
    Minus a b             -> definedNames a <> definedNames b
    ArrayOf t             -> definedNames t
    RecordOf _ ps         -> concatMap (definedNames . snd) ps
    At _ t                -> definedNames t
    Bind _ t              -> definedNames t
    Applied _ ts          -> concatMap definedNames ts
    _namesNone            -> []

-- Each of a refinement's arguments put in place by what it is given, wherever its name is
-- written as a type: a refinement argument by that type, a data argument by its singleton, which
-- is how a value is written in a type. A type binds no type's name, a binder naming a value, so
-- nothing put in place is captured; a relation's name is never an argument's.
substitute :: Map.Map Text Type -> Type -> Type
substitute given = go
    where
    go = \case
        Named (RDefined name) | Just t <- Map.lookup name given -> t
        Union a b    -> Union (go a) (go b)
        Inter a b    -> Inter (go a) (go b)
        Minus a b    -> Minus (go a) (go b)
        ArrayOf t    -> ArrayOf (go t)
        RecordOf o ps -> RecordOf o [ (key, go t) | (key, t) <- ps ]
        At place t   -> At place (go t)
        Bind name t  -> Bind name (go t)
        Applied n ts -> Applied n (map go ts)
        other        -> other


-- A place as <k ↦ p> writes it
renderPlace :: Place -> Text
renderPlace = \case
    KeyAt      key -> key
    PositionAt i   -> T.pack (show i)


-- A refinement as a message writes it: by its name, as a type is written
renderRefinement :: Refinement -> Text
renderRefinement = \case
    RUri          -> "uri"
    RDate         -> "date"
    RText         -> "text"
    RLine         -> "line"
    RNumber       -> "number"
    RInteger      -> "integer"
    RNatural      -> "natural"
    RBoolean      -> "boolean"
    RRecord       -> "record"
    RArray        -> "array"
    RSequence     -> "sequence"
    RFunction     -> "function"
    RValue        -> "value"
    RData         -> "data"
    RProcedure    -> "procedure"
    RRefinement   -> "refinement"
    RDuration     -> "duration"
    RDefined name -> name
