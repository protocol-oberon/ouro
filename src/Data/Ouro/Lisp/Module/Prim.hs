-- The primitives: the modules of ouro/prim, by kind, whose functions are written in Haskell.
-- Such a module has no file: it is its names, each the built-in that implements it, so that
-- a primitive can be named for its module, text/length, and implemented by a built-in of
-- another name. Importing one is importing any module, (import ouro/prim/number) giving
-- number/- and number//.
module Data.Ouro.Lisp.Module.Prim
( primModules
) where

import qualified Data.Map.Strict as Map
import           Data.Text       (Text)


-- Each primitive module by its path, with its names, each the built-in implementing it. A
-- built-in that takes more than one kind is in no module until it is split, + until ++ joins
-- texts, len and contains until each kind has its own.
primModules :: Map.Map Text (Map.Map Text Text)
primModules = Map.fromList
    [ ("ouro/prim/number", same ["-", "*", "/", "gt", "geq", "lt", "leq", "min", "max"]) ]
    where
    same names = Map.fromList [ (name, name) | name <- names ]
