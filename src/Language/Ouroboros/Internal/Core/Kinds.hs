{-|
Description : The kinds of node in the JSON-LD tree, promoted to index it
Stability   : internal
-}
module Language.Ouroboros.Internal.Core.Kinds where

-- Type.
--
-- The kinds of node in a JSON-LD document (Core.Json), promoted with DataKinds to index
-- it. 'Primitive' is a value: a leaf, a record or an array. A record has no metadata: a context
-- is an ordinary key, so no other kind is needed.
data Type
    -- JLD
    = Primitive
    deriving (Show, Eq)
