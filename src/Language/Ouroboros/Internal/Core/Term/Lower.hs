{-|
Description : The typed surface tree written back as S.Expr, for the phases that read it still
Stability   : internal
-}
-- The typed tree written as @S.Expr@, each form as the parser writes it, so that a phase moved to
-- 'Term' hands the phases after it the tree they read today, byte for byte. A span is made
-- absolute by its declaration's 'Placement', its start the place @S.Expr@ holds. It goes with
-- @S.Expr@ once the last of them reads 'Term'.
module Language.Ouroboros.Internal.Core.Term.Lower
( lower
, lowerItem
, lowerType
, emptyMark
) where

import           Data.Text                                   (Text)
import           Language.Ouroboros.Internal.Core.Term.Span  (Placement, Span (..), absolute)
import           Language.Ouroboros.Internal.Core.Term.Types
import qualified Language.Ouroboros.Internal.Core.Tree       as S
import qualified Language.Ouroboros.Internal.Core.Type       as R
import           Text.Megaparsec                             (SourcePos)


-- The mark empty is read as until a written type gives its kind; it cannot be written
emptyMark :: Text
emptyMark = "%empty"


-- An expression as the parser writes it, in the declaration its spans are counted from
lower :: Placement -> Term Span -> S.Expr
lower placement = go
    where
    at   = place placement
    form = S.Form . at
    sym  = S.Symbol . at

    go = \case
        Name      s name              -> sym s name
        EmptyMark s                   -> sym s emptyMark
        Lit       s literal           -> S.Literal (at s) (lowerLiteral literal)
        Hole      s hole              -> S.Hole (at s) hole
        Apply     s f        args     -> form s (go f : map go args)
        Chain     s first    rest     -> S.Chain (at s) (go first) [ (operator op, operand o) | (op, o) <- rest ]
        Fn        s params   body     -> form s [sym s "fn", form s (map fnParam params), go body]
        Case      s subject  branches -> form s (sym s "case" : go subject : map branch branches)
        Where     s bindings body     -> form s [sym s "let", form s (concatMap binding bindings), go body]
        Record    s items             -> form s (map item items)
        Array     s elements          -> form s (sym s "make" : sym s "array" : map go elements)
        Range     s start    end      -> form s [sym s "%range", go start, go end]
        Empty     s          kind     -> form s [sym s "make", sym s (kindName kind)]
        Assert    s e        written  -> form s [sym s "%infix", go e, sym s "assert", typeOf written]
        With      s first    pairs    -> form s (sym s "with" : go first : map pairOf pairs)
        Pipe      s first    steps    -> form s (sym s "->" : go first : map step steps)
        Given     s ty                -> S.TypeValue (at s) ty
        UnreadType written -> typeOf written

    typeOf = lowerType placement
    item   = lowerItem placement

    operator (Operator s name) = S.Operator (at s) name

    operand = \case
        Operand t       -> go t
        Asked   written -> typeOf written

    -- A typed parameter is its name asserted in the type, as an assertion is written
    fnParam = \case
        Plain s name         -> sym s name
        Typed s name written -> form s [sym s "%infix", sym s name, sym s "assert", typeOf written]

    branch (Branch s h result) = form s [caseHead h, go result]

    caseHead = \case
        Otherwise  s       -> sym s "otherwise"
        ArrayPat   s els   -> form s (map patElem els)
        BinderHead s hole  -> S.Hole (at s) hole
        TypeHead   written -> typeOf written

    patElem = \case
        PatBinder s hole    -> S.Hole (at s) hole
        PatNested s els     -> form s (map patElem els)
        PatLit    s literal -> S.Literal (at s) (lowerLiteral literal)

    -- A where's binding is its binder, then its value, the bindings side by side in one form
    binding (s, name, value) = [form s [sym s "%binder", S.Literal (at s) (S.Str name)], go value]

    -- A with's pair, at its key's place
    pairOf (WithPair _ keyAt key value) = form keyAt [sym keyAt "%attr", S.Literal (at keyAt) (S.Str key), go value]

    -- A step written without its first argument: a call is its form, a name alone a form of it, and
    -- a with a with of its one pair, at the with's place
    step = \case
        StepCall t
            -> case go t of
                   S.Form p xs -> S.Form p xs
                   f           -> S.Form (S.exprPos f) [f]

        StepWith pair@(WithPair withAt _ _ _)
            -> form withAt [sym withAt "with", pairOf pair]

    kindName = \case
        EmptyRecord -> "record"
        EmptyArray  -> "array"


-- A record's line as the parser writes it, a pair or an include, alone as in a record
lowerItem :: Placement -> Item Span -> S.Expr
lowerItem placement = \case
    Pair    s key value -> form s [sym s "%attr", S.Literal (at s) (S.Str key), lower placement value]
    Include s e         -> form s [sym s "%inlay", lower placement e]
    where
    at   = place placement
    form = S.Form . at
    sym  = S.Symbol . at


-- A type as the parser writes it, for S.readType, in the declaration its spans are counted from
lowerType :: Placement -> TypeTerm Span -> S.Expr
lowerType placement = go
    where
    at   = place placement
    form = S.Form . at
    sym  = S.Symbol . at

    go = \case
        TName     s name               -> sym s name
        TLit      s literal            -> S.Literal (at s) (lowerLiteral literal)
        TBinder   s hole               -> S.Hole (at s) hole
        TTyped    s holeAt   hole    t -> form s [sym s "assert", S.Hole (at holeAt) hole, go t]
        TApply    s f        args      -> form s (go f : map go args)
        THas      s keyAt    key       -> form s [sym s "has", sym keyAt key]
        TRecord   s _        []        -> sym s "record"
        TRecord   s R.Open   maplets   -> form s (sym s "record" : map maplet maplets)
        TRecord   s R.Closed maplets   -> form s [sym s "%closed", form s (sym s "record" : map maplet maplets)]
        TUnion    s a        b         -> form s [sym s "union", go a, go b]
        TInter    s a        b         -> form s [sym s "intersect", go a, go b]
        TMinus    s a        b         -> form s [sym s "setminus", go a, go b]
        TComputed e                    -> lower placement e
        TUnconverted e -> e

    maplet (Maplet s key t) = form s [sym s "at", sym s key, go t]


-- A span's start in its file: the one place S.Expr holds
place :: Placement -> Span -> SourcePos
place placement = absolute placement . spanOffset

lowerLiteral :: Literal -> S.LiteralValue
lowerLiteral = \case
    Str  s -> S.Str s
    Num  n -> S.Num n
    Bool b -> S.Bool b
