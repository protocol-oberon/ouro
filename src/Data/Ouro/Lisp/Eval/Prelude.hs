-- The prelude: the names in scope without an import, each with where it comes from and what
-- it is. Every place that asks whether a name is in scope unimported asks here. Built for now
-- from the built-in tables; later read from ouro/prelude's exports, and chosen per project.
module Data.Ouro.Lisp.Eval.Prelude
( Prelude
, PreludeEntry (..)
, defaultPrelude
) where

import qualified Data.Map.Strict              as Map
import           Data.Ouro.Lisp.Eval.Builtins (builtinArity, builtinRegistry)
import           Data.Ouro.Lisp.Eval.Types    (NativeFunction)
import           Data.Text                    (Text)


-- A name the prelude puts in scope: the module it comes from, its implementation, and, for a
-- built-in, how many arguments it takes and the hint a wrong count gives
data PreludeEntry = PreludeEntry
    { entryOrigin  :: Text
    , entryHandler :: NativeFunction
    , entryArity   :: Maybe (Int, Text)
    }

type Prelude = Map.Map Text PreludeEntry


-- Every built-in, from ouro/prim
defaultPrelude :: Prelude
defaultPrelude = Map.mapWithKey entry builtinRegistry
    where
    entry name handler = PreludeEntry "ouro/prim" handler (Map.lookup name builtinArity)
