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
-- built-in that takes more than one kind is in no kind's module: each kind's has its own, len
-- being text/length and array/length. Those are legacy's, which ouro/prelude re-exports until
-- they are errors, at 0.10.0.0, when it goes; + joins number's once it adds numbers only.
primModules :: Map.Map Text (Map.Map Text Text)
primModules = Map.fromList
    [ ("ouro/prim/number",  same ["-", "*", "/", "gt", "geq", "lt", "leq", "min", "max"])
    , ("ouro/prim/text",    same ["++", "to-string", "split", "upper-case", "lower-case", "trim", "starts-with", "ends-with", "slice", "pad-start", "replace-all"]
                            <> own "text" ["length", "contains"])
    , ("ouro/prim/array",   same ["size", "zip", "distinct", "union", "intersect", "setminus", "subset", "unions", "intersections"]
                            <> own "array" ["length", "contains", "join"])
    , ("ouro/prim/record",  own "record" ["eq-unordered", "distinct", "union", "adjoin"])
    , ("ouro/prim/value",   same ["eq", "neq"])
    , ("ouro/prim/boolean", same ["not"])
    , ("ouro/prim/legacy",  same ["+", "len", "contains", "join"])
    ]
    where
    same names     = Map.fromList [ (name, name) | name <- names ]
    own kind names = Map.fromList [ (name, kind <> "/" <> name) | name <- names ]
