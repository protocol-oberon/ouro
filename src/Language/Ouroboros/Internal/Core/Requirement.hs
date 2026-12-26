{-|
Description : A requirement: a type in a role, and whom its failure blames
Stability   : internal
-}
module Language.Ouroboros.Internal.Core.Requirement where

import           Data.Text                             (Text)
import qualified Data.Text                             as T
import           GHC.Generics                          (Generic)
import           Language.Ouroboros.Internal.Core.Type (Refinement, Type, renderType)
import           Text.Megaparsec                       (SourcePos)


-- Role.
--
-- What a value was required for, where a requirement is checked. Who is blamed follows from
-- it: an argument's caller, a result's function, an assertion itself.
data Role
    = ArgumentOf Callee Int  -- The nth argument of a call, counted from 1
    | ResultOf   Callee      -- What a function returns, under its return type
    | Assertion              -- <x ⊢ p>, a statement written in Ouro
    | Asked                  -- <x ∈ p>, a question: outside, the answer is false, never an error
    | CaseResult             -- What a case's branch gives, under the case's result type, (case ⊢ T …)
    deriving (Show, Eq, Ord, Generic)


-- The function a requirement belongs to, as it is called: how it is identified, never what
-- kind it is, so a procedure and a refinement are named alike
data Callee
    = Defined Text    -- A defined function, by its name as written: a procedure or a refinement
    | Primitive Text  -- A built-in, by its name in the primitive registry: text/length, +
    | Lambda          -- A fn
    deriving (Show, Eq, Ord, Generic)


-- Who a failure is reported against: the two sides of a call, and an assertion alone
data Party
    = Caller         -- Whoever called the function, for an argument it supplied
    | Called Callee  -- The function called, for the result it made
    | Itself         -- The assertion, which only its own expression can break
    deriving (Show, Eq, Ord, Generic)


-- Blame, read off the role, never stored: an argument is supplied by the caller, so a failed
-- argument blames the caller; a result is made by the function called, so a failed result
-- blames it; an assertion has one party. Findler and Felleisen's split of a function type into
-- its negative and positive positions.
blame :: Role -> Party
blame = \case
    ArgumentOf _ _  -> Caller
    ResultOf callee -> Called callee
    Assertion       -> Itself
    Asked           -> Itself
    CaseResult      -> Itself


-- Failure.
--
-- A value outside a requirement, as data: what was required and where it is written, the value
-- given, as a reader's sketch and as its kind, the role it was required in, and the trail from
-- the requirement down to the part that failed. The error renders it as the failing branch of
-- the check tree; an interactive view renders the whole tree from the same data; an error's code
-- reads its kinds, role and the trail's last step. Blame is derived from the role, never stored.
data Failure = Failure
    { required   :: Type              -- The type as written: (searched-nothing-in dealer-ledgers)
    , requiredAt :: SourcePos         -- Where it is written: a binder, a return type, an assertion
    , given      :: Text              -- A sketch of the value, for a reader
    , givenKind  :: Maybe Refinement  -- The value's kind, its built-in refinement, for an error's code
    , role       :: Role              -- What the value was required for
    , trail      :: [Step]            -- From the requirement down to the part that failed, outermost first
    , found      :: Maybe Text        -- A sketch of the part that failed, where the trail ends; none without one
    , rule       :: Maybe Text        -- The failing refinement's doc, the rule it states
    , stated     :: Rules             -- The rules the failure crossed, outermost first
    , givenValue :: Maybe Text        -- The value as a reader is shown it, 5, when it is a singleton
    , conservation :: Maybe Text      -- Why a conserving call's result is outside: its argument, or its body
    }
    deriving (Show, Eq, Ord, Generic)


-- Rules.
--
-- The rules a failure crossed on its way out, outermost first, as data the error renders: each
-- defined refinement it came out through puts its own in front, as the trail's steps are, so a
-- failure carries exactly the rules of the types it failed, and a branch given up, a union's
-- operand the value was in the other of, takes its rules with it. Where the trail says where the
-- value failed, the rules say why. A set-builder's conditions, once each is named, add their own.
newtype Rules = Rules [Rule]
    deriving (Show, Eq, Ord, Generic)

instance Semigroup Rules where
    Rules outer <> Rules inner = Rules (outer <> inner)

instance Monoid Rules where
    mempty = Rules []


-- One rule: a refinement's doc, the refinement as it was applied, Classified "painting"
data Rule
    = RefinementRule Type Text
    deriving (Show, Eq, Ord, Generic)


-- The rules, one a line, each its refinement as written in a type and its doc:
-- Classified "painting": A record classified as the term.
renderRules :: Rules -> Text
renderRules (Rules rules) = T.intercalate "\n" (map rendered rules)
    where
    rendered (RefinementRule refinement doc) = renderType refinement <> ": " <> doc


-- One boundary a failure crossed on its way out: where, which part of the value, and the type
-- checked there
data Step = Step
    { stepAt   :: SourcePos
    , stepPart :: Part
    , stepType :: Type
    }
    deriving (Show, Eq, Ord, Generic)


-- Which part of a value a step checked
data Part
    = Element Int  -- An array's element, counted from 1
    | Key Text     -- A record's value at a key
    | Missing Text -- A key the record does not have
    | Extra Text   -- A key the record has and its closed record type does not list
    | Body Text    -- Inside a refinement's body, by the refinement's name: an error there, never an answer
    | Asks Text    -- The type a refinement asks of its subject, by the refinement's name: the value outside it
    | Given Text Int -- An argument a type gives a refinement, by its name and place, counted from 1,
                     -- the subject first: outside its parameter's type, an error, never an answer
    | Whole        -- The value itself
    deriving (Show, Eq, Ord, Generic)
