{-|
Description : @ouro/prim@'s modules, each its names and the built-ins implementing them
Stability   : internal
-}
-- The primitives: the modules of ouro/prim, by kind, whose functions are written in Haskell.
-- Such a module has no file: it is its names, each the built-in that implements it, so that
-- a primitive can be named for its module, text/length, and implemented by a built-in of
-- another name. Importing one is importing any module, (import ouro/prim/number) giving
-- number/- and number//.
module Language.Ouroboros.Internal.Modules.Prim
( primModules
) where

import qualified Data.Map.Strict as Map
import           Data.Text       (Text)


-- Each primitive module by its path, with its names, each the built-in implementing it. Each
-- operation is one kind's, as no built-in takes more than one kind: a length is text/length or
-- array/length, + adds numbers only.
primModules :: Map.Map Text (Map.Map Text Text)
primModules = Map.fromList
    [ ("ouro/prim/number",  same ["+", "-", "*", "/", "gt", "geq", "lt", "leq", "min", "max"])
    , ("ouro/prim/text",    same ["++", "to-string", "split", "upper-case", "lower-case", "trim", "starts-with", "ends-with", "slice", "pad-start", "replace-all"]
                            <> own "text" ["length", "contains"])
    , ("ouro/prim/array",   same ["size", "zip", "distinct", "union", "intersect", "setminus", "subset", "unions", "intersections"]
                            <> own "array" ["length", "contains", "join"])
    , ("ouro/prim/record",  own "record" ["eq-unordered", "distinct", "union", "adjoin"])
    , ("ouro/prim/value",   same ["eq", "neq"])
    , ("ouro/prim/boolean", same ["not"])
    ]
    where
    same names     = Map.fromList [ (name, name) | name <- names ]
    own kind names = Map.fromList [ (name, kind <> "/" <> name) | name <- names ]
