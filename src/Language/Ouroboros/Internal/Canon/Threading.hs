
{-|
Description : A pipeline threaded, each step given the value before it
Stability   : internal
-}
module Language.Ouroboros.Internal.Canon.Threading
( threading
) where

import qualified Language.Ouroboros.Internal.Core.Tree as S


-- threading.
--
-- (-> x step ...) threads a value through its steps, each step receiving the value before:
--
--   (-> x (f a) (g b))   (g (f x a) b)       a step's head is called with the value first
--   (-> x f)             (f x)               a bare name is called with the value
--   (-> x (g b ?))       (%apply (fn (%1) (g b %1)) x)
--                                            a step that is a function, as a placeholder is,
--                                            is called with the value
--
-- Runs before 'construct', top-down, so a step is rewritten
-- before it is desugared: in (-> x (with :k v)), 'with' sees x as its base. '%apply' cannot be
-- written in Ouro: a form headed by a fn is an array, so the evaluator applies it instead.
threading :: S.Expr -> S.Expr
threading = \case
    S.Form _ (S.Symbol _ "->" : start : steps)
        -> threading (foldl thread start steps)

    S.Form     pos items    -> S.Form     pos (map threading items)
    S.Asserted pos ty inner -> S.Asserted pos ty (threading inner)
    leaf                    -> leaf

    where
    thread value step = case step of
        S.Form pos (S.Symbol _ (S.formName -> "fn") : _) -> S.Form pos [S.Symbol pos "%apply", step, value]
        S.Form pos (headExpr@(S.Symbol _ _) : args)      -> S.Form pos (headExpr : value : args)
        S.Symbol pos _                                   -> S.Form pos [step, value]
        other                                            -> S.Form (S.exprPos other) [S.Symbol (S.exprPos other) "%apply", other, value]
