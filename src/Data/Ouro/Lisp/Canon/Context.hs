module Data.Ouro.Lisp.Canon.Context
( contexts
) where

import           Data.List                     (partition)
import           Data.Ouro.Lisp.Canon.Traverse (bottomUp)
import qualified Data.Ouro.Lisp.Surface        as S


-- contexts.
--
-- A record's context is the ordinary key "@context", an attribute pair like any other. The
-- Lisp's ':context' is read as that key, put first in its record, where a record's context was
-- always written:
--
--   (:id x :context e :a 1)    (:@context e :id x :a 1)
--
-- Nothing else is done with it: a record has no metadata, and a context is put first by a
-- vocabulary's function, (linked-art/document r). Only a record's pairs are moved, never a
-- call's arguments. This rewrite goes with the Lisp surface.
contexts :: S.Expr -> S.Expr
contexts = bottomUp $ \case
    S.Form pos items
        | not (headed items)
        , (written@(_ : _), others) <- partition isContext items
        -> S.Form pos (map renamed written <> others)
    other
        -> other
    where
    -- A call is headed by its function's name; a record's first item is a pair or an inlay
    headed = \case
        S.Symbol _ _ : _ -> True
        _notACall        -> False

    isContext = \case
        S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str "context"), _] -> True
        _other                                                         -> False

    renamed = \case
        S.Form pos [attr, S.Literal keyPos (S.Str _), valExpr] -> S.Form pos [attr, S.Literal keyPos (S.Str "@context"), valExpr]
        other                                                  -> other
