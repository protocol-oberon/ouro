{-|
Description : @with@: a base with items written over it
Stability   : internal
-}
module Language.Ouroboros.Internal.Canon.With
( withForms
) where

import           Language.Ouroboros.Internal.Canon.Traverse (bottomUp)
import qualified Language.Ouroboros.Internal.Core.Tree      as S


-- withForms.
--
-- (with base item ...) is base with items written over it, layered as inlay layers:
--
--   (with base :k v)   ((inlay base) :k v)
--   (with base)        base
--
-- Written attribute pairs win over the base's, and an array base has its elements spliced.
-- Runs after 'threading', so a 'with' step of (-> x ...) has already received x as its base.
withForms :: S.Expr -> S.Expr
withForms = bottomUp $ \case
    S.Form pos (S.Symbol sPos "with" : base : items)
        -> case items of
               [] -> base
               _  -> S.Form pos (S.Form sPos [S.Symbol sPos "%inlay", base] : items)
    other
        -> other
