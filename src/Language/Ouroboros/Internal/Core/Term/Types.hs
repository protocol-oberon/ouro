{-|
Description : The surface tree, typed: each form its own constructor
Stability   : internal
-}
-- The source as the parser reads it, each form a constructor of its own where @S.Expr@ tells them
-- apart by a string at their head. It holds what the parser writes and no more: Canon's forms are
-- not here, and names are as written. Each node holds an annotation @a@: the parser writes its
-- 'Core.Term.Span.Span', relative to its declaration, and a pass may give each node what it
-- learns of it, a name resolved or a type, by 'fmap' or 'traverse', with no tree of its own.
-- 'Core.Term.Lower' writes it back as @S.Expr@, so the phases move to it one at a time.
module Language.Ouroboros.Internal.Core.Term.Types
( Term (..)
, Literal (..)
, Operator (..)
, Operand (..)
, FnParam (..)
, Branch (..)
, CaseHead (..)
, PatElem (..)
, Item (..)
, WithPair (..)
, Step (..)
, EmptyKind (..)
, TypeTerm (..)
, Maplet (..)
) where

import           Data.Text                             (Text)
import qualified Language.Ouroboros.Internal.Core.Tree as S
import qualified Language.Ouroboros.Internal.Core.Type as R


-- An expression as written
data Term a
    = Name      a Text                                           -- a value's name, or an operator in ( ), (+)
    | EmptyMark a                                                -- empty, its kind not yet given by a type
    | Lit       a Literal                                        -- a text, a number or a boolean
    | Hole      a Text                                           -- ?x, ?..rest, a binder where a pattern is read
    | Apply     a (Term a)            [Term a]                   -- f a b: any atom at the head, its arguments
    | Chain     a (Term a)            [(Operator a, Operand a)]  -- a + b * c: operands and operators in turn, as
                                                                 -- written, before fixity groups them
    | Fn        a [FnParam a]         (Term a)                   -- fn x (y : T) => e
    | Case      a (Term a)            [Branch a]                 -- x | head = result …
    | Where     a [(a, Text, Term a)] (Term a)                   -- e where a = 1, the bindings then the body
    | Record    a [Item a]                                       -- a record's lines, or ( k = v; include r )
    | Array     a [Term a]                                       -- [ a | b ]
    | Range     a (Term a)            (Term a)                   -- [ 1 .. n ]
    | Empty     a EmptyKind                                      -- empty :: Record, its kind given and made
    | Assert    a (Term a)            (TypeTerm a)               -- e :: T
    | With      a (Term a)            [WithPair a]               -- r with k = v with l = w
    | Pipe      a (Term a)            [Step a]                   -- e |> f a with k = v, a with among the steps
    | Given     a R.Type                                         -- a type given as a value, asks Number
    | UnreadType (TypeTerm a)                                    -- a type in ( ) read as no type: kept as written
    | Unconverted S.Expr                                         -- a part the parser does not yet write as Term,
                                                                 -- while it moves: deleted when the move ends
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- A literal as written
data Literal
    = Str  Text      -- "Olympia", a prose block
    | Num  Double    -- 1863, 2.5e-3
    | Bool Bool      -- true, false
    deriving (Show, Eq)

-- An operator in a chain, where it is written
data Operator a
    = Operator a Text   -- its name in the compiler's spelling: eq for ==
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- What follows an operator in a chain: a value, or, after ∈, a type
data Operand a
    = Operand (Term a)       -- the next operand of a + b
    | Asked   (TypeTerm a)   -- the type after ∈, x ∈ Number
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- A parameter of a function written in place
data FnParam a
    = Plain a Text                -- x
    | Typed a Text (TypeTerm a)   -- (x : Number), the type asserted of the argument
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- A case's branch
data Branch a
    = Branch a (CaseHead a) (Term a)   -- its head, then the value it gives
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- How a case's branch picks the values it gives for
data CaseHead a
    = Otherwise  a                          -- otherwise, the rest
    | ArrayPat   a            [PatElem a]   -- [ ?x | ?..rest ], an array's shape
    | BinderHead a            Text          -- ?x alone, any value, named
    | TypeHead   (TypeTerm a)               -- a type asked of the subject
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- An element of an array pattern
data PatElem a
    = PatBinder a Text            -- ?x, or ?..rest last
    | PatNested a [PatElem a]     -- [ … ], an array within, matched by its own pattern
    | PatLit    a Literal         -- 6, "a", true: the element equal to it
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- A line of a record
data Item a
    = Pair    a Text     (Term a)   -- key = value
    | Include a (Term a)            -- include r, its pairs first
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- A pair a with sets
data WithPair a
    = WithPair a a Text (Term a)   -- the with's place, the key's, the key and its value
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- A step of a pipeline
data Step a
    = StepCall (Term a)         -- f a, called with the value so far as its first argument
    | StepWith (WithPair a)     -- with k = v, among |> steps
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- The kinds an empty value is made in
data EmptyKind
    = EmptyRecord   -- empty :: Record
    | EmptyArray    -- empty :: Array
    deriving (Show, Eq)


-- A type as written, before it is read as a type
data TypeTerm a
    = TName     a        Text                                     -- a type's name, Number, or a value's, a or count
    | TLit      a        Literal                                  -- a value written in a type, its singleton
    | TBinder   a        Text                                     -- ?x, any value, named
    | TTyped    a        a            Text          (TypeTerm a)  -- (?n : T): a value of T, named, the binder's own
                                                                  -- place second
    | TApply    a        (TypeTerm a) [TypeTerm a]                -- Gt 1600, Vector a n
    | THas      a        a            Text                        -- Has key, the key's place second
    | TRecord   a        R.Openness   [Maplet a]                  -- Record k -> T .., Record alone with no maplets
    | TUnion    a        (TypeTerm a) (TypeTerm a)                -- a ∪ b
    | TInter    a        (TypeTerm a) (TypeTerm a)                -- a ∩ b
    | TMinus    a        (TypeTerm a) (TypeTerm a)                -- a ∖ b
    | TComputed (Term a)                                          -- Gt (limit + 1): a value computed, its operators
                                                                  -- grouped by the built-ins' order
    | TUnconverted S.Expr                                         -- a type the parser does not yet write as a
                                                                  -- TypeTerm, while it moves: deleted when it ends
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- A record type's maplet
data Maplet a
    = Maplet a Text (TypeTerm a)   -- k -> T, at the key's place
    deriving (Show, Eq, Functor, Foldable, Traversable)
