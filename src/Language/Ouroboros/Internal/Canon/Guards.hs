{-|
Description : A @case@'s conditions as heads its subject is asked of
Stability   : internal
-}
module Language.Ouroboros.Internal.Canon.Guards
( guardOperators
, guards
) where

import           Data.Maybe                                    (isJust)
import           Data.Text                                     (Text)
import qualified Data.Text                                     as T
import           Language.Ouroboros.Internal.Canon.Connectives (connectives)
import           Language.Ouroboros.Internal.Canon.Traverse    (topDown)
import qualified Language.Ouroboros.Internal.Core.Tree         as S
import qualified Language.Ouroboros.Internal.Core.Type         as R


-- guards.
--
-- Turns the conditions of a case into (%when cond) heads, which the evaluator takes when
-- cond is true and skips when it is false:
--
--   ((when (has book ntp46)) e)   ((%when (has book ntp46)) e)
--   ((∈ uri) e)                   ((%when (%in %target uri)) e)
--   ((gt 3) e)                    ((%when (%in %target (gt 3))) e)
--   ((lt limit) e)                ((%when (%in %target (lt limit))) e)
--   ((lt (+ limit 1)) e)          ((%when (lt %target (+ limit 1))) e)
--
-- A comparison with values written, or named, is a relation given all but its subject, so it
-- asks, as (∈ (gt 3)) does: a target outside its domain takes the next branch. A name is read
-- where the type is, a value bound there, as any name in a type is. One with a value computed is
-- a call on the target, as a type never takes an expression; so is one naming a qualified name,
-- which a type does not yet read.
--
-- A guard is about the case's target, which it takes first, as a '->' step takes the value
-- threaded into it: a comparison, or ∈, whose subject comes first. The case binds
-- its target once, to a name that cannot be written in Ouro, and the condition names it:
--
--   (case x ((lt 10) e) ...)   (let ((%bind "%target" x)) (case %target ((%when (lt %target 10)) e) ...))
--
-- A branch head is matched, not evaluated, so 'connectives' left it alone; a condition is
-- evaluated, so it is run on it here. A comparison takes two
-- operands, so a guard takes one: ((lt 10 20) e) is (lt %target 10 20), an arity error.
-- Top-down, after 'bindings', so the binding is written as bindings writes one.
guards :: S.Expr -> S.Expr
guards = topDown $ \case
    S.Form pos (cSym@(S.Symbol _ (S.formName -> "case")) : target : branches)
        | any comparesTarget branches
        -> S.Form pos [ S.Symbol pos "%let"
                      , S.Form pos [S.Form pos [S.Symbol pos "%bind", S.Literal pos (S.Str "%target"), target]]
                      , S.Form pos (cSym : S.Symbol pos "%target" : map condition branches)
                      ]
        | otherwise
        -> S.Form pos (cSym : target : map condition branches)
    other
        -> other

    where
    -- A branch whose head is a condition gets a (%when cond) head. A malformed (when ...)
    -- becomes the condition itself, which the evaluator reports as a misplaced when.
    condition = \case
        S.Form bPos [S.Form gPos [S.Symbol wPos "when", cond], body]
            -> S.Form bPos [S.Form gPos [S.Symbol wPos "%when", evaluated cond], body]
        S.Form bPos [whenForm@(S.Form gPos (S.Symbol wPos "when" : _)), body]
            -> S.Form bPos [S.Form gPos [S.Symbol wPos "%when", whenForm], body]
        S.Form bPos [section@(S.Form gPos (S.Symbol _ op : operands@(_ : _))), body]
            | op `elem` guardOperators, all written operands, Right ty <- S.readType section
            -> asking bPos gPos ty body
        S.Form bPos [head', body]
            | Just ty <- typeHead head'
            -> asking bPos (S.exprPos head') ty body
        S.Form bPos [S.Form gPos (opNode@(S.Symbol _ op) : operands), body]
            | S.formName op `elem` guardHeads
            -> S.Form bPos [ S.Form gPos [S.Symbol gPos "%when", evaluated (S.Form gPos (opNode : S.Symbol gPos "%target" : operands))]
                           , body ]
        branch
            -> branch

    -- The branch asking its head of the target, as (∈ T) does, binders bound in it
    asking bPos gPos ty body =
        S.Form bPos [ S.Form gPos [ S.Symbol gPos "%when"
                                  , S.Form gPos [ S.Symbol gPos "%in", S.Symbol gPos "%target"
                                                , S.Asserted gPos ty (S.Hole gPos "%subject") ] ]
                    , body ]

    -- A head that is a type, asked of the target: a refinement's name, a set expression, a record
    -- or maplet type, binders and all. Not otherwise; not a value written, which is matched as
    -- written; not a pattern, nor a condition, a question or a comparison, each read as before
    typeHead = \case
        S.Symbol _ "otherwise"
            -> Nothing
        head'@(S.Symbol _ _)
            -> either (const Nothing) Just (S.readType head')
        head'@(S.Form _ (S.Symbol _ op : _))
            | S.formName op `notElem` ("when" : guardHeads)
            -> either (const Nothing) Just (S.readType head')

        -- <?n ⊢ number>, which 'typing' has already made an assertion: a binder, as written
        S.Asserted _ ty (S.Hole _ hole)
            | Just name <- T.stripPrefix "?" hole, not (T.null name), not (".." `T.isPrefixOf` name)
            -> Just (R.Bind name ty)
        _notAType
            -> Nothing

    comparesTarget = \case
        S.Form _ [S.Form _ (S.Symbol _ op : _), _] | S.formName op `elem` guardHeads -> True
        S.Form _ [head', _]                                                          -> isJust (typeHead head')
        _notAGuard                                                                   -> False

    guardHeads = "in" : "satisfies" : guardOperators

    -- The passes a condition would have had, had it not been in a branch head
    evaluated = connectives

    -- A value written, a text or a number, or named, which a type can take
    written = \case
        S.Literal _ (S.Str _) -> True
        S.Literal _ (S.Num _) -> True
        S.Symbol _ name       -> not ("/" `T.isInfixOf` name)
        _computed             -> False


-- The comparisons that can head a case guard
guardOperators :: [Text]
guardOperators = ["geq", "gt", "leq", "lt", "eq", "neq"]
