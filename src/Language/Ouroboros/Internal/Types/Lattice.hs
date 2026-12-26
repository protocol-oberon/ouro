{-|
Description : Types as sets ordered by inclusion: meet, join and what is judged from what is written
Stability   : internal
-}
module Language.Ouroboros.Internal.Types.Lattice
( Known (..)
, builtInsOnly
, Kind (..)
, Shape (..)
, shape
, holdsNothing
, certainlyMeet
, heldKinds
, member
, within
, simplify
) where

import           Data.List                                   (sortOn)
import qualified Data.Map.Strict                             as Map
import           Data.Maybe                                  (isNothing)
import           Data.Set                                    (Set)
import qualified Data.Set                                    as Set
import           Data.Text                                   (Text)
import           Language.Ouroboros.Internal.Core.Signatures (Signature (..), builtinSignatures)
import           Language.Ouroboros.Internal.Core.Type       (Openness (..), Place (..), Refinement (..),
                                                              Singleton (..), Type (..), binderNames)
import           Language.Ouroboros.Internal.Types.Builtin   (Node (..), builtIns)


-- Types are sets of values ordered by inclusion, a lattice: ∩ its meet, ∪ its join, the type no
-- value is in its bottom. What is decided here is decided from what is written, never from a
-- value: the built-ins' kinds, which no value shares, and the order the built-ins are drawn in;
-- record and array types by width and depth; singletons; and the domain a refinement defined in
-- Ouro declares, which its body can only narrow. Every answer is sound and none is complete:
-- where inclusion is not known it is not claimed, so a type is never called empty, nor one type
-- within another, unless it is.


-- What is known beyond the kinds: whether a value written in a type is in a built-in refinement
-- that more than its kind decides, uri, date, duration, line; and the domain a refinement defined
-- in Ouro declares its subject with. Nothing is unknown, never taken for a yes or a no.
data Known = Known
    { singletonIn    :: Refinement -> Singleton -> Maybe Bool
    , declaredDomain :: Text -> [Type] -> Maybe Type
      -- A refinement defined in Ouro: its subject's type, given its arguments, each put in place;
      -- Nothing for a name no refinement has, or given more or fewer than it takes
    , relationHolds  :: Text -> [Singleton] -> Singleton -> Maybe Bool
      -- Whether a built-in relation, given these values, holds of a value written
    }


-- The kinds alone, and the order of the built-ins: what a message knows with no module at hand
builtInsOnly :: Known
builtInsOnly = Known
    { singletonIn    = \_ _ -> Nothing
    , declaredDomain = \_ _ -> Nothing
    , relationHolds  = \_ _ _ -> Nothing
    }


-- The kinds of value, which share no value: every value has exactly one
data Kind = KText | KNumber | KBoolean | KRecord | KArray | KProcedure | KRefinement
    deriving (Show, Eq, Ord, Enum, Bounded)


-- An upper bound on the values a type holds: some kinds, or a finite set of values. Empty, it
-- holds none.
data Shape
    = Kinds  (Set Kind)
    | Values (Set Singleton)
    deriving (Show, Eq)


-- The values a type may hold, an upper bound: a value outside it is outside the type
shape :: Known -> Type -> Shape
shape known = shapeOf known Set.empty


shapeOf :: Known -> Set Text -> Type -> Shape
shapeOf known seen = \case
    -- A refinement defined in Ouro holds no more than its domain, given its arguments; one met
    -- again, all kinds
    Named (RDefined name)
        | Set.notMember name seen, Just domain <- declaredDomain known name []
        -> shapeOf known (Set.insert name seen) domain
        | otherwise
        -> Kinds everyKind

    Applied name args
        | Just domain <- declaredDomain known name args
        -> case Set.member name seen of
               False -> shapeOf known (Set.insert name seen) domain
               True  -> Kinds everyKind

    Named refinement
        -> Kinds (kindsOf refinement)

    Is value
        -> Values (Set.singleton value)

    Union a b
        -> joined (go a) (go b)

    -- A finite set met with a type keeps the values not known to be outside it; numbers bounded
    -- by bounds that leave none are none
    Inter a b
        | Just bounds <- interval (Inter a b), emptyInterval bounds
        -> nothing
        -- A closed record type met with one asking a key it does not list, or two closed
        -- listing different keys: no record has exactly the keys of one and those of the other
        | Just pa <- recordPairs a, Just pb <- recordPairs b, keysClash pa pb
        -> nothing
        | otherwise
        -> case (go a, go b) of
               (Values vs, _)      -> Values (Set.filter (\v -> memberOf known seen v b /= Just False) vs)
               (_, Values vs)      -> Values (Set.filter (\v -> memberOf known seen v a /= Just False) vs)
               (Kinds k, Kinds k') -> Kinds (Set.intersection k k')

    -- Only a whole kind, or a value known to be in what is taken away, leaves for certain
    Minus a b
        -> case go a of
               Values vs -> Values (Set.filter (\v -> memberOf known seen v b /= Just True) vs)
               Kinds k   -> Kinds (k `Set.difference` wholeKindsOf b)

    -- The empty array is in every array type, so none is empty
    ArrayOf _
        -> Kinds (Set.singleton KArray)

    -- A key whose type holds nothing is a key no record can have
    RecordOf _ pairs
        | any (isEmpty . go . snd) pairs -> nothing
        | otherwise                      -> Kinds (Set.singleton KRecord)

    At (KeyAt _) t
        | isEmpty (go t) -> nothing
        | otherwise      -> Kinds (Set.singleton KRecord)

    At (PositionAt _) t
        | isEmpty (go t) -> nothing
        | otherwise      -> Kinds (Set.singleton KArray)

    Bind _ t
        -> go t

    -- A relation holds no more than its domain; size of no length, nothing
    Applied name args
        -> case (relationDomain name, name, args) of
               (Just _, "size", [lengths]) | isEmpty (go lengths) -> nothing
               (Just domain, _, _)                                -> go domain
               (Nothing, _, _)                                    -> Kinds everyKind

    where
    go = shapeOf known seen

    nothing = Kinds Set.empty

    joined (Kinds k) (Kinds k')    = Kinds (Set.union k k')
    joined (Values v) (Values v')  = Values (Set.union v v')
    joined (Kinds k) (Values vs)   = Kinds (Set.union k (Set.map singletonKind vs))
    joined (Values vs) (Kinds k)   = Kinds (Set.union k (Set.map singletonKind vs))

    -- The kinds a type holds every value of

-- Whether a type holds no value, as far as is known: true only when it holds none
holdsNothing :: Known -> Type -> Bool
holdsNothing known = isEmpty . shape known


isEmpty :: Shape -> Bool
isEmpty = \case
    Kinds k   -> Set.null k
    Values vs -> Set.null vs


-- Whether a value written in a type is in another type: Nothing when it is not known
member :: Known -> Singleton -> Type -> Maybe Bool
member known = memberOf known Set.empty


memberOf :: Known -> Set Text -> Singleton -> Type -> Maybe Bool
memberOf known seen value = \case
    -- In a refinement defined in Ouro only if in its domain, and then its body decides
    Named (RDefined name)
        | Set.notMember name seen, Just domain <- declaredDomain known name []
        -> case memberOf known (Set.insert name seen) value domain of
               Just False -> Just False
               _maybe     -> Nothing
        | otherwise
        -> Nothing

    -- So too given its arguments: outside its domain with them in place, outside it
    Applied name args
        | Just domain <- declaredDomain known name args
        -> case (Set.member name seen, memberOf known (Set.insert name seen) value domain) of
               (False, Just False) -> Just False
               _maybe              -> Nothing

    Named refinement
        | Set.notMember (singletonKind value) (kindsOf refinement) -> Just False
        | wholeKind refinement                                    -> Just True
        | otherwise                                               -> singletonIn known refinement value

    Is other     -> Just (other == value)
    Union a b    -> anyOf (go a) (go b)
    Inter a b    -> allOf (go a) (go b)
    Minus a b    -> allOf (go a) (not <$> go b)
    ArrayOf _    -> Just False
    RecordOf _ _ -> Just False
    At _ _       -> Just False
    Bind _ t     -> go t

    -- In a relation if in its domain and the relation, given the values written, holds of it; a
    -- number against a bound written is compared here
    Applied name args
        -> case relationDomain name of
               Just domain | go domain == Just False -> Just False
               Just _ | IsNumber n <- value, Just bounds <- interval (Applied name args)
                                                   -> Just (inInterval n bounds)
               Just _ | Just values <- traverse written args
                                                   -> relationHolds known name values value
               _unknown                            -> Nothing

    where
    go = memberOf known seen value

    written = \case
        Is v       -> Just v
        _notAValue -> Nothing

    anyOf (Just True) _          = Just True
    anyOf _ (Just True)          = Just True
    anyOf (Just False) (Just False) = Just False
    anyOf _ _                    = Nothing

    allOf (Just False) _         = Just False
    allOf _ (Just False)         = Just False
    allOf (Just True) (Just True) = Just True
    allOf _ _                    = Nothing


-- Whether every value of the first type is in the second, as far as is known: true only when
-- it is. Binders name values and leave the set as it is.
within :: Known -> Type -> Type -> Bool
within known = withinOf known Set.empty


withinOf :: Known -> Set Text -> Type -> Type -> Bool
withinOf known seen a b
    | a == b                  = True
    | holdsNothing known a    = True
    | otherwise               = case (a, b) of
        (_, Named RValue)     -> True
        (Bind _ x, _)         -> go x b
        (_, Bind _ y)         -> go a y
        (Union x y, _)        -> go x b && go y b
        (_, Inter x y)        -> go a x && go a y
        (Is value, _)         -> member known value b == Just True
        (_, Minus x y)        -> go a x && holdsNothing known (Inter a y)

        -- A meet is within what either side is within; a difference, what its first side is
        (Inter x y, _)
            | go x b || go y b -> True
        (Minus x _, _)
            | go x b           -> True
        (_, Union x y)
            | go a x || go a y -> True

        -- A refinement defined in Ouro is within its domain, the declared edge
        (Named (RDefined name), _)
            | Set.notMember name seen, Just domain <- declaredDomain known name []
            , withinOf known (Set.insert name seen) domain b
            -> True

        (Applied name args, _)
            | Set.notMember name seen, Just domain <- declaredDomain known name args
            , withinOf known (Set.insert name seen) domain b
            -> True

        (Named r, Named r')
            | builtIn r, builtIn r' -> builtInWithin r r'

        -- Within a whole kind when it holds no other kind
        (_, Named r')
            | wholeKind r', kindsHeld a `Set.isSubsetOf` kindsOf r' -> True

        -- Records by width and depth: each key the second asks, the first asks too, narrower; into
        -- a closed one, only a closed one asking no other key
        _   | Just (oa, pa) <- recordPairs a, Just (ob, pb) <- recordPairs b
            -> all (\(key, tb) -> any (`go` tb) [ ta | (k, ta) <- pa, k == key ]) pb
               && case ob of
                      Open   -> True
                      Closed -> oa == Closed && all ((`elem` map fst pb) . fst) pa

        -- Within a union as a union: every kind it may hold held whole by the union
        _   | Set.isSubsetOf (kindsHeld a) (wholeKindsOf b), not (Set.null (kindsHeld a))
            -> True

        -- Numbers by their bounds: each interval within the union's, merged
        _   | Just ia <- intervals a, Just ib <- intervals b
            -> intervalsWithin ia ib

        (ArrayOf x, ArrayOf y)                        -> go x y

        -- data through an array: one whose every element is data is
        (ArrayOf x, Named RData)                      -> go x b
        (At (PositionAt i) x, At (PositionAt j) y)    -> i == j && go x y
        _otherwise                                    -> False

    where
    go = withinOf known seen

    kindsHeld t = case shape known t of
        Kinds k   -> k
        Values vs -> Set.map singletonKind vs


-- A type written as simply as what is known allows, the same set of values: in a meet, an
-- operand another lies within says nothing more, and record types side by side are one; in a
-- join, an operand within another adds nothing. Of two that are the same set, the first is
-- kept, and an operand that names a part with a binder is never dropped.
simplify :: Known -> Type -> Type
simplify known = go
    where
    go = \case
        Inter a b    -> rebuild Inter (records (pruned narrower (conjuncts (Inter (go a) (go b)))))
        Union a b    -> rebuild Union (pruned wider (disjuncts (Union (go a) (go b))))
        Minus a b    -> Minus (go a) (go b)
        ArrayOf t    -> ArrayOf (go t)
        RecordOf o ps -> RecordOf o [ (key, go t) | (key, t) <- ps ]
        At place t   -> At place (go t)
        Bind name t  -> Bind name (go t)
        Applied n ts -> Applied n (map go ts)
        other        -> other

    conjuncts = \case
        Inter a b -> conjuncts a <> conjuncts b
        t         -> [t]

    disjuncts = \case
        Union a b -> disjuncts a <> disjuncts b
        t         -> [t]

    -- In a meet, t goes when another operand lies within it; in a join, when it lies within another
    narrower u t = within known u t
    wider u t    = within known t u

    pruned covers ts =
        case [ t | (i, t) <- indexed, not (any (dropping i t) indexed) ] of
            []   -> ts
            kept -> kept
        where
        indexed = zip [0 :: Int ..] ts
        dropping i t (j, u) = j /= i && null (binderNames t) && covers u t && (not (covers t u) || j < i)

    -- Record types side by side, (record <a ↦ p>) and <b ↦ q>, are one record type, a key
    -- written in both met, closed if either is. Ones whose keys clash, a closed type met with a
    -- key it does not list, hold nothing and are left as written, the emptiness the lint's.
    records ts = case [ rp | Just rp <- map recordLike ts ] of
        rps@(_ : _ : _) | not (clashing rps) -> merged ts
        _oneOrNone                           -> ts
        where
        merged = \case
            t : rest
                | Just _ <- recordLike t
                -> let alike = [ rp | Just rp <- map recordLike (t : rest) ]
                       open  = case any ((== Closed) . fst) alike of
                                   True  -> Closed
                                   False -> Open
                   in RecordOf open (combined (concatMap snd alike)) : [ u | u <- rest, isNothing (recordLike u) ]
                | otherwise
                -> t : merged rest
            []  -> []

        clashing = \case
            rp : rest -> any (keysClash rp) rest || clashing rest
            []        -> False

    recordLike = \case
        RecordOf o ps       -> Just (o, ps)
        At (KeyAt key) t    -> Just (Open, [(key, t)])
        _notARecordType     -> Nothing

    combined = foldl' (\acc (key, t) -> case lookup key acc of
                                            Just u  -> [ (k, metAt key u t k v) | (k, v) <- acc ]
                                            Nothing -> acc <> [(key, t)]) []

    metAt key u t k v = case k == key of
        True  -> Inter u t
        False -> v

    rebuild op = \case
        t : ts -> foldl' op t ts
        []     -> Named RValue


-- The pairs of a record type, or of record types met: the keys asked and their types, and
-- whether other keys are allowed, closed if any side is
recordPairs :: Type -> Maybe (Openness, [(Text, Type)])
recordPairs = \case
    Named RRecord       -> Just (Open, [])
    RecordOf o ps       -> Just (o, ps)
    At (KeyAt key) t    -> Just (Open, [(key, t)])
    Inter a b           -> met <$> recordPairs a <*> recordPairs b
    Bind _ t            -> recordPairs t
    _notARecordType     -> Nothing
    where
    met (o, ps) (o', qs) = (case (o, o') of
                                (Open, Open) -> Open
                                _closed      -> Closed, ps <> qs)

-- Whether two record types share no record: a closed one and a key the other asks that it does
-- not list, either way round, two closed ones thereby listing the same keys
keysClash :: (Openness, [(Text, Type)]) -> (Openness, [(Text, Type)]) -> Bool
keysClash (o, ps) (o', qs) = outside o ps qs || outside o' qs ps
    where
    outside Closed listed asked = any ((`notElem` map fst listed) . fst) asked
    outside Open   _      _     = False


-- The numbers a type holds as bounds, each an end and whether it is in: number, a number written,
-- a comparison with a number written, and their meets. ∞ is a number, at an end; NaN, in none
-- of them, is in number alone, so bounds decide emptiness and inclusion soundly, never coverage.
-- Nothing for any other type.
data Bound = Bound Double Bool
    deriving (Show, Eq)

-- Its lower end, its upper end, and whether it holds NaN, as number does and no bound does
data Interval = Interval Bound Bound Bool
    deriving (Show, Eq)


interval :: Type -> Maybe Interval
interval = \case
    Named RNumber                   -> Just (Interval bottom top True)
    Is (IsNumber n)                 -> Just (Interval (Bound n True) (Bound n True) False)
    Applied "gt"  [Is (IsNumber n)] -> Just (Interval (Bound n False) top False)
    Applied "geq" [Is (IsNumber n)] -> Just (Interval (Bound n True) top False)
    Applied "lt"  [Is (IsNumber n)] -> Just (Interval bottom (Bound n False) False)
    Applied "leq" [Is (IsNumber n)] -> Just (Interval bottom (Bound n True) False)
    Inter a b                       -> meetIntervals <$> interval a <*> interval b
    Bind _ t                        -> interval t
    _notBounded                     -> Nothing
    where
    bottom = Bound (-1 / 0) True
    top    = Bound (1 / 0) True


-- The numbers in both: the higher lower end and the lower upper end, an end left out if either
-- leaves it out, and NaN if both hold it
meetIntervals :: Interval -> Interval -> Interval
meetIntervals (Interval lo hi nan) (Interval lo' hi' nan') = Interval (higher lo lo') (lower hi hi') (nan && nan')
    where
    higher (Bound a inA) (Bound b inB) = case compare a b of
        GT -> Bound a inA
        LT -> Bound b inB
        EQ -> Bound a (inA && inB)

    lower (Bound a inA) (Bound b inB) = case compare a b of
        LT -> Bound a inA
        GT -> Bound b inB
        EQ -> Bound a (inA && inB)


emptyInterval :: Interval -> Bool
emptyInterval (Interval (Bound lo inLo) (Bound hi inHi) nan) = not nan && case compare lo hi of
    GT -> True
    EQ -> not (inLo && inHi)
    LT -> False


inInterval :: Double -> Interval -> Bool
inInterval n (Interval (Bound lo inLo) (Bound hi inHi) nan)
    | isNaN n   = nan
    | otherwise = above && below
    where
    above = case compare n lo of
        GT -> True
        EQ -> inLo
        LT -> False
    below = case compare n hi of
        LT -> True
        EQ -> inHi
        GT -> False


-- The kinds a type's values may be of, as far as is known
heldKinds :: Known -> Type -> Set Kind
heldKinds known t = case shape known t of
    Kinds k   -> k
    Values vs -> Set.map singletonKind vs


-- Whether two types certainly share a value: a kind both hold whole, a value written known to
-- be in both, or numbers' bounds whose meet holds some. Never claimed when unknown, so false is
-- "not known to", not "do not".
certainlyMeet :: Known -> Type -> Type -> Bool
certainlyMeet known a b =
    not (Set.null (Set.intersection (wholeKindsOf a) (wholeKindsOf b)))
    || witnessed a b || witnessed b a
    || maybe False (any (not . emptyInterval)) (meets <$> intervals a <*> intervals b)
    where
    meets xs ys = [ meetIntervals x y | x <- xs, y <- ys ]

    witnessed x y = case shape known x of
        Values vs -> any (\v -> member known v x == Just True && member known v y == Just True) (Set.toList vs)
        Kinds _   -> False


-- The kinds a type holds every value of: a whole kind's, and a union's of them
wholeKindsOf :: Type -> Set Kind
wholeKindsOf = \case
    Named refinement | wholeKind refinement -> kindsOf refinement
    Union a b                                -> Set.union (wholeKindsOf a) (wholeKindsOf b)
    Bind _ t                                 -> wholeKindsOf t
    _partOfAKind                             -> Set.empty


-- The numbers a type holds as a union of intervals: a union's are both sides', a meet's each
-- pair met; anything else bounded, its one interval. Nothing for a type that is not numbers
-- bounded.
intervals :: Type -> Maybe [Interval]
intervals = \case
    Union a b -> (<>) <$> intervals a <*> intervals b
    Inter a b -> (\xs ys -> [ meetIntervals x y | x <- xs, y <- ys ]) <$> intervals a <*> intervals b
    Bind _ t  -> intervals t
    t         -> pure <$> interval t


-- Every number of the first union in the second: NaN only if the second holds it, and each
-- interval of the first within one of the second's, merged where they meet or touch
intervalsWithin :: [Interval] -> [Interval] -> Bool
intervalsWithin as bs =
    (not (any holdsNaN as) || any holdsNaN bs)
    && all (\a -> emptyInterval (numbersOf a) || any (intervalWithin (numbersOf a)) merged) as
    where
    holdsNaN (Interval _ _ nan) = nan
    numbersOf (Interval lo hi _) = Interval lo hi False
    merged = mergeIntervals [ numbersOf b | b <- bs, not (emptyInterval (numbersOf b)) ]


-- Intervals that meet or touch, joined into one: sorted by their lower ends, each joined to the
-- last when it starts within or at its end, one of the two ends in
mergeIntervals :: [Interval] -> [Interval]
mergeIntervals = foldr joinTo [] . reverse . sortOn start
    where
    start (Interval (Bound lo inLo) _ _) = (lo, not inLo)

    joinTo next = \case
        last' : done | Just joined <- joining last' next -> joined : done
        done                                           -> next : done

    joining (Interval lo hi@(Bound h inH) nan) (Interval (Bound l inL) hi' nan') =
        case compare l h of
            LT                     -> Just (Interval lo (upper hi hi') (nan || nan'))
            EQ | inH || inL        -> Just (Interval lo (upper hi hi') (nan || nan'))
            _apart                 -> Nothing

    upper a@(Bound x inX) b@(Bound y inY) = case compare x y of
        GT -> a
        LT -> b
        EQ -> Bound x (inX || inY)


-- Every number of the first in the second: an empty one is within any, and NaN only within one
-- holding it
intervalWithin :: Interval -> Interval -> Bool
intervalWithin a@(Interval (Bound lo inLo) (Bound hi inHi) nan) (Interval (Bound lo' inLo') (Bound hi' inHi') nan') =
    emptyInterval a || (startsAfter && endsBefore && (not nan || nan'))
    where
    startsAfter = case compare lo lo' of
        GT -> True
        EQ -> inLo' || not inLo
        LT -> False
    endsBefore = case compare hi hi' of
        LT -> True
        EQ -> inHi' || not inHi
        GT -> False


-- A built-in relation's domain, its subject's type; Nothing for any other name
relationDomain :: Text -> Maybe Type
relationDomain name = case Map.lookup name builtinSignatures of
    Just (Signature ((_, domain) : _) _ _ _ (Just _)) -> Just domain
    _notARelation                                     -> Nothing


-- The kinds a built-in refinement holds values of
kindsOf :: Refinement -> Set Kind
kindsOf = \case
    RText       -> Set.singleton KText
    RLine       -> Set.singleton KText
    RUri        -> Set.singleton KText
    RDate       -> Set.singleton KText
    RDuration   -> Set.singleton KText
    RNumber     -> Set.singleton KNumber
    RInteger    -> Set.singleton KNumber
    RNatural    -> Set.singleton KNumber
    RBoolean    -> Set.singleton KBoolean
    RRecord     -> Set.singleton KRecord
    RArray      -> Set.singleton KArray
    RSequence   -> Set.fromList [KRecord, KArray]
    RProcedure  -> Set.singleton KProcedure
    RRefinement -> Set.singleton KRefinement
    RFunction   -> Set.fromList [KProcedure, KRefinement]
    RData       -> Set.fromList [KText, KNumber, KBoolean, KRecord, KArray]
    RValue      -> everyKind
    RDefined _  -> everyKind


everyKind :: Set Kind
everyKind = Set.fromList [minBound .. maxBound]


-- A refinement that holds every value of its kinds, decided by a value's kind alone. data is
-- not: a record or an array is data only when what it holds is
wholeKind :: Refinement -> Bool
wholeKind = \case
    RLine      -> False
    RUri       -> False
    RDate      -> False
    RDuration  -> False
    RInteger   -> False
    RNatural   -> False
    RData      -> False
    RDefined _ -> False
    _whole     -> True


builtIn :: Refinement -> Bool
builtIn = \case
    RDefined _ -> False
    _builtIn   -> True


singletonKind :: Singleton -> Kind
singletonKind = \case
    IsText    _ -> KText
    IsNumber  _ -> KNumber
    IsBoolean _ -> KBoolean


-- Whether a built-in lies within another, by the order they are drawn in: the second is the
-- first or above it. The regions are no nodes: everything lies within value; a text, a number
-- or a boolean within data, and data within nothing but itself and value; procedure and
-- refinement within function, the name for both.
builtInWithin :: Refinement -> Refinement -> Bool
builtInWithin r r' = case (r, r') of
    (_, RValue)               -> True
    (RData, _)                -> r' == RData
    (_, RData)                -> any (\scalar -> builtInWithin r scalar) [RText, RNumber, RBoolean]
    (RFunction, _)            -> r' == RFunction
    (_, RFunction)            -> r `elem` [RProcedure, RRefinement, RFunction]
    _inTheTree                -> maybe False (elem r') (pathTo builtIns)
    where
    pathTo (Node here _ children)
        | here == r = Just [here]
        | otherwise = (here :) <$> foldr (\child found -> maybe (pathTo child) Just found) Nothing children
