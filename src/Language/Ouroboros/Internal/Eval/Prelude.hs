{-|
Description : The prelude: the names in scope without an @import@
Stability   : internal
-}
-- The prelude: the names in scope without an import, each with where it comes from and what
-- it is. Every place that asks whether a name is in scope unimported asks here. Read from
-- ouro/prelude's exports, each a primitive re-exported, beside the compiler's own names that no
-- module holds yet; later chosen per project.
module Language.Ouroboros.Internal.Eval.Prelude
( Prelude
, PreludeEntry (..)
, defaultPrelude
, kernelBuiltin
, kernelNames
, preludeModule
, readPrelude
) where

import           Data.Bifunctor                              (first)
import qualified Data.Map.Strict                             as Map
import           Data.Text                                   (Text)
import qualified Data.Text                                   as T
import           Language.Ouroboros.Internal.Core.Module     (exports, importPath, imports, qualifierOf, splitQualified)
import           Language.Ouroboros.Internal.Core.Signatures (builtinArity)
import           Language.Ouroboros.Internal.Core.Value      (Imported (..), NativeFunction, emptyEnv)
import           Language.Ouroboros.Internal.Eval.Builtins   (primitiveRegistry)
import           Language.Ouroboros.Internal.Modules.Bundled (bundled)
import           Language.Ouroboros.Internal.Modules.Prim    (primModules)
import           Language.Ouroboros.Internal.Syntax.Parser   (parseModule)
import           Lens.Micro                                  ((^.))


-- A name the prelude puts in scope: the module it comes from, its implementation, and, for a
-- built-in, how many arguments it takes and the hint a wrong count gives
data PreludeEntry = PreludeEntry
    { entryOrigin  :: Text
    , entryHandler :: NativeFunction
    , entryArity   :: Maybe (Int, Text)
    }

type Prelude = Map.Map Text PreludeEntry


-- ouro/prelude's names, and the compiler's own, as a table, for what asks of names alone
defaultPrelude :: Prelude
defaultPrelude =
       Map.map (entry "ouro/prelude") preludeNatives
    <> Map.fromList [ (name, entry "ouro/prim" name) | name <- kernelNames ]


-- ouro/prelude as a module of primitives, as the loader would link it, for an evaluation that
-- loads no module: its names, each the built-in implementing it
preludeModule :: Imported
preludeModule = Imported
    { importedPath      = "ouro/prelude"
    , importedRoot      = emptyEnv
    , importedExports   = Map.keysSet preludeNatives
    , importedNatives   = preludeNatives
    , importedReexports = Map.empty
    , importedFixities  = []
    }


-- A name the compiler puts in scope beside any prelude, and the built-in it is
kernelBuiltin :: Text -> Maybe NativeFunction
kernelBuiltin name = case name `elem` kernelNames of
    True  -> Map.lookup name primitiveRegistry
    False -> Nothing


-- ouro/prelude's names, each the built-in it re-exports. The prelude is bundled, and a test
-- reads it, so one that cannot be read never ships: it is the compiler's error, not the program's.
preludeNatives :: Map.Map Text Text
preludeNatives = case readPrelude of
    Right natives -> natives
    Left problem  -> error ("ouro/prelude cannot be read: " <> problem)


-- The names in scope that no module holds yet: dates, durations and their shifts, until where
-- they belong is decided, and the one the parser writes, which cannot be written in Ouro
kernelNames :: [Text]
kernelNames =
    [ "years", "months", "days", "hours", "minutes", "seconds"
    , "shift/forward", "shift/backward", "shift/forward-through", "shift/backward-through"
    , "duration/add", "date/before", "date/after"
    , "%range" ]


-- ouro/prelude's exports, each followed through its import to the primitive it names, offered
-- by the part after the qualifier: number/- as -, the built-in -. Read without the loader, so
-- it reads primitives only, and passes over a name the prelude defines itself, asks, written
-- in Ouro; the loader links ouro/prelude as any module, its own functions among its names.
readPrelude :: Either String (Map.Map Text Text)
readPrelude = do
    (file, source) <- maybe (Left "it is not bundled") Right (Map.lookup "ouro/prelude" bundled)
    m              <- first show (parseModule file source)
    let paths = Map.fromList [ (qualifierOf i, importPath i) | i <- m ^. imports ]
    Map.fromList . concat <$> traverse (primitive paths . fst) (m ^. exports)

    where
    primitive paths name = case splitQualified name of
        Just (qualifier, offered)
            | Just path    <- Map.lookup qualifier paths
            , Just builtin <- Map.lookup path primModules >>= Map.lookup offered
            -> Right [(offered, builtin)]
        Nothing
            -> Right []
        _notAPrimitive
            -> Left ("'" <> T.unpack name <> "' is no primitive")


entry :: Text -> Text -> PreludeEntry
entry origin builtin = PreludeEntry origin (primitiveRegistry Map.! builtin) (Map.lookup builtin builtinArity)
