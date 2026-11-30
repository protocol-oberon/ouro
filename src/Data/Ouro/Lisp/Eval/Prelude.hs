-- The prelude: the names in scope without an import, each with where it comes from and what
-- it is. Every place that asks whether a name is in scope unimported asks here. Read from
-- ouro/prelude's exports, each a primitive re-exported, beside the compiler's own names that no
-- module holds yet; later chosen per project.
module Data.Ouro.Lisp.Eval.Prelude
( Prelude
, PreludeEntry (..)
, defaultPrelude
, kernelNames
, readPrelude
) where

import           Data.Bifunctor                (first)
import qualified Data.Map.Strict               as Map
import           Data.Ouro.Lisp.Eval.Builtins  (builtinArity, primitiveRegistry)
import           Data.Ouro.Lisp.Eval.Types     (NativeFunction)
import           Data.Ouro.Lisp.Lexer          (tokenize)
import           Data.Ouro.Lisp.Module.Bundled (bundled)
import           Data.Ouro.Lisp.Module.Prim    (primModules)
import           Data.Ouro.Lisp.Module.Types   (exports, importPath, imports, qualifierOf, splitQualified)
import           Data.Ouro.Lisp.Parser         (parseModule)
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import           Lens.Micro                    ((^.))


-- A name the prelude puts in scope: the module it comes from, its implementation, and, for a
-- built-in, how many arguments it takes and the hint a wrong count gives
data PreludeEntry = PreludeEntry
    { entryOrigin  :: Text
    , entryHandler :: NativeFunction
    , entryArity   :: Maybe (Int, Text)
    }

type Prelude = Map.Map Text PreludeEntry


-- ouro/prelude's names, and the compiler's own. The prelude is bundled, and a test reads it, so
-- one that cannot be read never ships: it is the compiler's error, not the program's.
defaultPrelude :: Prelude
defaultPrelude = case readPrelude of
    Right prelude -> prelude <> Map.fromList [ (name, entry "ouro/prim" name) | name <- kernelNames ]
    Left problem  -> error ("ouro/prelude cannot be read: " <> problem)


-- The names in scope that no module holds yet: dates, durations and their shifts, until where
-- they belong is decided, and the two Canon writes, which cannot be written in Ouro
kernelNames :: [Text]
kernelNames =
    [ "years", "months", "days", "hours", "minutes", "seconds"
    , "shift", "shift/forward", "shift/backward", "shift/forward-through", "shift/backward-through"
    , "duration/add", "date/before", "date/after"
    , "%adjoin", "%range" ]


-- ouro/prelude's exports, each followed through its import to the primitive it names, offered
-- by the part after the qualifier: number/- as -. The prelude holds primitives only, for now.
readPrelude :: Either String Prelude
readPrelude = do
    (file, source) <- maybe (Left "it is not bundled") Right (Map.lookup "ouro/prelude" bundled)
    m              <- first show (tokenize file source >>= parseModule)
    let paths = Map.fromList [ (qualifierOf i, importPath i) | i <- m ^. imports ]
    Map.fromList <$> traverse (primitive paths . fst) (m ^. exports)

    where
    primitive paths name = case splitQualified name of
        Just (qualifier, offered)
            | Just path    <- Map.lookup qualifier paths
            , Just builtin <- Map.lookup path primModules >>= Map.lookup offered
            -> Right (offered, entry "ouro/prelude" builtin)
        _notAPrimitive
            -> Left ("'" <> T.unpack name <> "' is no primitive")


entry :: Text -> Text -> PreludeEntry
entry origin builtin = PreludeEntry origin (primitiveRegistry Map.! builtin) (Map.lookup builtin builtinArity)
