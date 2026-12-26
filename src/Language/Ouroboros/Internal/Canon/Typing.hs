{-|
Description : Assertions and questions as the nodes the evaluator reads
Stability   : internal
-}
module Language.Ouroboros.Internal.Canon.Typing
( typing
) where

import           Language.Ouroboros.Internal.Core.Requirement (Role (CaseResult))
import qualified Language.Ouroboros.Internal.Core.Tree        as S


-- typing.
--
-- ⊢ asserts and ∈ asks, each of a value and a refinement written by its name, in a type
-- position: the name is never evaluated, so no binding changes what it names. ⊢ becomes an
-- Asserted node, the assertion the evaluator reads, and ∈ the question %in asks:
--
--   (⊢ x string)         Asserted string x                 the value, or a type error at x
--   <x ⊢ titled>         Asserted titled x
--   (∈ x titled)         (%in x titled)                    true or false
--   ((∈ titled) e)       ((%in titled) e)                  a case branch's head
--   (fn ⊢ number (<n ⊢ number>) e)   the fn with its return type and its parameters' asserted
--
-- %in is in, written so that no binding, of satisfies or any name, can capture it. Any other
-- shape is left as it is, for the evaluator to report as a misplaced assert or in. Runs after
-- 'infix', so <x ⊢ p> is already (⊢ x p); and after 'threading', so a chain <x ⊢ p ⊢ q>,
-- which infix threads, is read.
typing :: S.Expr -> S.Expr
typing = \case
    S.Form _ [S.Symbol _ "assert", value, written]
        | Right ty <- S.readType written
        -> S.Asserted (S.exprPos written) ty (typing value)
    S.Form pos [S.Symbol _ "in", value, written]
        | Right ty <- S.readType written
        -> S.Form pos [S.Symbol pos "%in", typing value, subjectless (S.exprPos written) ty]
    S.Form pos [S.Symbol _ "in", written]
        | Right ty <- S.readType written
        -> S.Form pos [S.Symbol pos "%in", subjectless (S.exprPos written) ty]

    -- A fn's return type, (fn ⊢ number (n) body), becomes an Asserted node around its
    -- parameters, which the fn reads as its return type. Its parameters' binders are read as any (⊢ x p)
    S.Form pos (fnHead@(S.Symbol _ (S.formName -> "fn")) : S.Symbol _ "assert" : written : params@(S.Form _ _) : body)
        | Right ty <- S.readType written
        -> typing (S.Form pos (fnHead : S.Asserted (S.exprPos written) ty params : body))

    -- (case ⊢ T subject branch …): each branch's result required in T, as it returns, the case
    -- blamed, its author having stated the type
    S.Form pos (cSym@(S.Symbol _ (S.formName -> "case")) : S.Symbol _ "assert" : written : subject : branches)
        | Right ty <- S.readType written
        -> typing (S.Form pos (cSym : subject : map (resultIn (S.exprPos written) ty) branches))

    S.Form     pos items          -> S.Form     pos (map typing items)
    S.Asserted pos ty inner       -> S.Asserted pos ty (typing inner)
    S.Required pos ty role inner  -> S.Required pos ty role (typing inner)
    leaf                          -> leaf

    where
    resultIn tPos ty = \case
        S.Form bPos [head', body] -> S.Form bPos [head', S.Required tPos ty CaseResult body]
        malformed                 -> malformed

    -- A refinement on its own, as the parser reads the old spelling at the end of a form
    subjectless tPos ty = S.Asserted tPos ty (S.Hole tPos "%subject")
