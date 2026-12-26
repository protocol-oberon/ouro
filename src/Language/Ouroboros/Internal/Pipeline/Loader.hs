{-|
Description : Modules loaded: each read, parsed, linted, desugared and analysed once, then linked
Stability   : internal
-}
-- Loading the modules a module imports. Each is read, parsed, linted, desugared and
-- analysed on its own, loaded once however often it is imported, and linked into its own root
-- frame.
module Language.Ouroboros.Internal.Pipeline.Loader
( LoadEnv (..)
, Linked (..)
, LoaderT
, Lookup (..)
, ModuleKey (..)
, Resolved (..)
, bundledOnly
, bundledRead
, bundledRoots
, fromSources
, hostLoader
, movedModules
, readModuleSource
, loadImports
, loadModules
, loadPrelude
, runLoader
) where

import           Control.Monad.Reader                           (ReaderT (..), asks, local)
import           Control.Monad.State.Strict                     (StateT, gets, modify, runStateT)
import           Control.Monad.Trans                            (lift)
import           Control.Monad.Validate                         (refute, runValidateT)
import           Control.Monad.Writer                           (runWriterT, tell)
import           Data.Either                                    (lefts, partitionEithers, rights)
import           Data.Foldable                                  (traverse_)
import           Data.Functor.Identity                          (runIdentity)
import           Data.List.NonEmpty                             (NonEmpty)
import qualified Data.List.NonEmpty                             as NE
import qualified Data.Map.Lazy                                  as Lazy
import qualified Data.Map.Strict                                as Map
import qualified Data.Set                                       as Set
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Language.Ouroboros.Internal.Analysis           (analyseModule)
import qualified Language.Ouroboros.Internal.Analysis.Lint      as LN
import qualified Language.Ouroboros.Internal.Canon              as Canon
import           Language.Ouroboros.Internal.Core.Error         (ErrorContext, OuroError (..), OuroWarning (..))
import           Language.Ouroboros.Internal.Core.Module        (Import (..), Module (..), acceptedCalls, exports,
                                                                 fixities, imports, offeredName, qualifierOf,
                                                                 splitQualified)
import           Language.Ouroboros.Internal.Core.Names         (valueName)
import qualified Language.Ouroboros.Internal.Core.Value         as L
import           Language.Ouroboros.Internal.Diagnostic.Message (ambiguousModule, importCycle, moduleNotFound,
                                                                 moduleUnreadable, withBlurb)
import           Language.Ouroboros.Internal.Diagnostic.Monad   (CompilerT)
import           Language.Ouroboros.Internal.Modules.Bundled    (bundled, bundledPaths)
import           Language.Ouroboros.Internal.Modules.Prim       (primModules)
import           Language.Ouroboros.Internal.Syntax.Fixity      (builtinFixities, coherent, groupModule)
import qualified Language.Ouroboros.Internal.Syntax.Parser      as MLP
import           Lens.Micro                                     ((&), (.~), (^.))
import           Text.Megaparsec                                (SourcePos, initialPos)


-- A module's identity: a bundled module by its path, or one of the host's by the key the
-- host gave it. The two never meet, so a host's key can be any text.
data ModuleKey
    = BundledModule Text
    | HostModule Text
    deriving (Eq, Ord, Show)


-- What the host found for an import: the key of the module it names, the files looked for
-- when there is none, the files of a module in more than one root, or an import the host
-- refuses, with its own error (the command line refuses one spelt in another case than its file)
data Resolved
    = Resolved Text
    | Missing [FilePath]
    | Ambiguous [FilePath]
    | Rejected ErrorContext


-- What reading a module found: its file, for positions, and its source, or a file that
-- cannot be read, and why
data Lookup
    = Found FilePath Text
    | Unreadable FilePath Text


-- Where modules come from, which the host gives: the command line's files, a test's map, an
-- embedding program's own store. The host resolves an import, from the module importing it
-- (Nothing for the file compiled and the modules of a build) and the path imported, to a key
-- of its choosing, and reads a module by that key. Keys are only compared, and shown in an
-- import cycle, so a host gives readable ones. Imports of the bundled modules never reach the
-- host (see 'bundledRoots'). The import stack is the modules being loaded, innermost first:
-- importing one of them again would be a cycle.
--
-- A host may name a prelude of its own, a project's :prelude, with where it is named, and say
-- which of its modules see it: the file compiled always does. Every other module sees
-- ouro/prelude, and so does every module loaded while the project's prelude is (see 'preludeOf').
data LoadEnv m = LoadEnv
    { resolveModule      :: Maybe Text -> Text -> m Resolved
    , readModule         :: Text -> m Lookup
    , importStack        :: [ModuleKey]
    , projectPrelude     :: Maybe (SourcePos, Text)
    , seesProjectPrelude :: Text -> Bool
    , loadingPrelude     :: Bool
    -- How a host's module is read, its file and source into its warnings and module: the Lisp's
    -- until the test suites' programs are ML, a project on disk's ML
    , readHostSource     :: FilePath -> Text -> ([OuroWarning], Either OuroError Module)
    }


-- A loaded module: its canonical form, its prelude, the modules it imports by qualifier, and
-- the module linked into its own root frame, which is what importing it gives
data Linked = Linked
    { linkedModule  :: Module
    , linkedPrelude :: Maybe L.Imported
    , linkedImports :: Map.Map Text L.Imported
    , linkedRoot    :: L.Imported
    }


-- The modules loaded so far, by key, each linked, or the errors it failed with
type Loaded = Map.Map ModuleKey (Either (NonEmpty OuroError) Linked)

-- The cache of loaded modules is a State *under* ValidateT. A StateT above it would build
-- its <*> from >>=, and stop at the first error, so two missing imports would report one
-- (see Control.Monad.Validate's documentation). ReaderT's <*> is the <*> of the monad below
-- it, so it keeps the errors of independent imports together.
type LoaderT m = ReaderT (LoadEnv m) (CompilerT (StateT Loaded m))


-- Runs a loader as part of a compile: its warnings are told, and its errors raised, each once.
-- A module that failed fails every module that imports it with the same errors (see 'loadKey').
runLoader :: Monad m => LoadEnv m -> LoaderT m a -> CompilerT m a
runLoader env loader = do
    ((result, warnings), _loaded) <- lift (lift (runStateT (runWriterT (runValidateT (runReaderT loader env))) Map.empty))
    tell warnings
    either (refute . NE.nub) pure result


-- A load run on its own, its errors returned rather than raised, so they can be kept. The
-- warnings it tells and the modules it loads are kept as ever, being below the errors.
attempt :: Monad m => LoaderT m a -> LoaderT m (Either (NonEmpty OuroError) a)
attempt loader = ReaderT (lift . runValidateT . runReaderT loader)


-- The roots reserved for the modules bundled with the compiler: the language's primitives and
-- prelude (ouro), its library (std), Linked Art's patterns (linked-art) and Getty's AAT (aat).
-- An import whose first segment is one of them names a bundled module, whatever the host
-- holds, so linked-art/base means the same in every program that runs Ouro. A list, not the
-- folders that happen to exist, so that a root is reserved before it holds a module, ouro
-- with no folder of its own, and std while it is empty.
bundledRoots :: Set.Set Text
bundledRoots = Set.fromList ["ouro", "std", "linked-art", "aat"]


-- The bundled modules that have moved, by their old path. An import of an old path is read as
-- the new one, the same module, warned of with the path to write, until it is an error. Linked
-- Art's patterns were std's, and are linked-art's, so that std is the language's own library.
movedModules :: Map.Map Text Text
movedModules = Map.fromList
    [ ("std/" <> name, "linked-art/" <> name)
    | name <- ["actor", "base", "digital", "exhibition", "object", "provenance", "time", "vocab"] ]


-- Only the modules bundled with the compiler
bundledOnly :: Monad m => LoadEnv m
bundledOnly = fromSources Map.empty


-- Modules given as sources in memory, by path, as well as the bundled ones. A module at
-- path a/b is read as the file a/b.ouro, and its key is its path.
fromSources :: Monad m => Map.Map Text Text -> LoadEnv m
fromSources sources = hostLoader resolver reader
    where
    resolver _importer path = pure $ case Map.member path sources of
                                         True  -> Resolved path
                                         False -> Missing [T.unpack path <> ".ouro"]
    reader key = let file = T.unpack key <> ".ouro"
                 in pure (maybe (Unreadable file "No module has this key.") (Found file) (Map.lookup key sources))


-- A host's loader from how it resolves an import and reads a module, with no prelude of its
-- own: every module sees ouro/prelude
hostLoader :: (Maybe Text -> Text -> m Resolved) -> (Text -> m Lookup) -> LoadEnv m
hostLoader resolver reader = LoadEnv
    { resolveModule      = resolver
    , readModule         = reader
    , importStack        = []
    , projectPrelude     = Nothing
    , seesProjectPrelude = const True
    , loadingPrelude     = False
    , readHostSource     = readModuleSource
    }


-- The modules a module imports, by qualifier. The imports are independent, so every one
-- that fails is reported.
loadImports :: Monad m => Module -> LoaderT m (Map.Map Text L.Imported)
loadImports m = Map.fromList <$> traverse (\imp -> (qualifierOf imp,) <$> loadImport imp) (m ^. imports)


-- The prelude of the file compiled: the host's, a project's :prelude, or else ouro/prelude. A
-- project's is loaded as a module of its own is, from no importer, and every module loaded
-- while it is sees ouro/prelude, or the prelude would need itself to load. It is loaded before
-- anything else, so a module it reaches sees ouro/prelude wherever else it is imported.
loadPrelude :: Monad m => LoaderT m L.Imported
loadPrelude = asks projectPrelude >>= \case
    Just (pos, path) -> local (\env -> env { importStack = [], loadingPrelude = True })
                              (linkedRoot <$> (resolve pos path >>= loadKey pos path))
    Nothing          -> loadOuroPrelude


-- ouro/prelude, loaded as any bundled module is, once however many modules see it
loadOuroPrelude :: Monad m => LoaderT m L.Imported
loadOuroPrelude = linkedRoot <$> (resolve pos ouroPrelude >>= loadKey pos ouroPrelude)
    where
    pos = initialPos (T.unpack ouroPrelude)


-- The module whose names every module sees unqualified unless its project names another, but
-- for ouro/prim's and itself, which would need themselves to load
ouroPrelude :: Text
ouroPrelude = "ouro/prelude"


-- The prelude a module sees: none for ouro/prelude, which starts from an empty scope (ouro/prim's
-- modules have no source); ouro/prelude for the other bundled modules, for every module loaded
-- while a project's prelude is, and for a host's module that does not see the project's; else
-- the project's
preludeOf :: Monad m => ModuleKey -> LoaderT m (Maybe L.Imported)
preludeOf key = do
    loading <- asks loadingPrelude
    sees    <- asks seesProjectPrelude
    case key of
        BundledModule name | name == ouroPrelude -> pure Nothing
        BundledModule _                          -> Just <$> loadOuroPrelude
        HostModule name | loading || not (sees name) -> Just <$> loadOuroPrelude
                        | otherwise                  -> Just <$> loadPrelude


-- Modules loaded by path, each with what it imports, as a build loads every module of a
-- project: through the one cache, so a module imported by many is still loaded once. A
-- module that cannot be loaded is reported at the position given with it. The modules are
-- independent, so every one that fails is reported. The prelude is loaded first, so a module
-- it reaches sees ouro/prelude, however the modules are ordered.
loadModules :: Monad m => [(SourcePos, Text)] -> LoaderT m [Linked]
loadModules modules = loadPrelude *> traverse (\(pos, path) -> resolve pos path >>= loadKey pos path) modules


-- One import: the module, loaded and linked the first time it is imported. A module that is
-- still being loaded is a cycle, since imports go one way: the cycle is
-- named from that module, without the modules whose loading led to it.
loadImport :: Monad m => Import -> LoaderT m L.Imported
loadImport imp = do
    key   <- resolve (importPos imp) (importPath imp)
    stack <- asks importStack
    case key `elem` stack of
        True  -> refute (pure (OuroError (importPos imp) (importCycle (map keyText (dropWhile (/= key) (reverse (key : stack)))))))
        False -> linkedRoot <$> loadKey (importPos imp) (importPath imp) key


-- The module a path names, from the module importing it: a bundled one when the path's first
-- segment is a bundled folder, and otherwise the host's. A bundled module imports only bundled
-- ones, so the host is never asked from one. Anything wrong is reported at the given position.
resolve :: Monad m => SourcePos -> Text -> LoaderT m ModuleKey
resolve pos path
    -- An old std/ path of a module moved to linked_art/, warned of until 0.10.0.0, is refused
    -- naming where it is
    | Just moved <- Map.lookup path movedModules
        = refute (pure (OuroError pos (moduleNotFound path [] bundledPaths
                                       & withBlurb ("'" <> path <> "' is now " <> valueName moved <> ": import " <> valueName moved <> "."))))
    | Map.member path primModules
        = pure (BundledModule path)
    | T.takeWhile (/= '/') path `Set.member` bundledRoots
        = case Map.member path bundled of
              True  -> pure (BundledModule path)
              False -> notFound []
    | otherwise
        = asks importStack >>= \case
              BundledModule _ : _ -> notFound []
              HostModule key : _  -> fromHost (Just key)
              []                  -> fromHost Nothing
    where
    fromHost importer = do
        resolver <- asks resolveModule
        fromBase (resolver importer path) >>= \case
            Resolved key     -> pure (HostModule key)
            Missing searched -> notFound searched
            Ambiguous files  -> refute (pure (OuroError pos (ambiguousModule path (map T.pack files))))
            Rejected context -> refute (pure (OuroError pos context))

    notFound searched = refute (pure (OuroError pos (moduleNotFound path searched bundledPaths)))


-- The module with a key, loaded and linked the first time it is asked for, or the errors it
-- failed with then, raised again, so a module that cannot be loaded is reported once, however
-- many import it. Who asks does not change a failure: a module that fails through one still
-- being loaded is on a cycle with it. A file that cannot be read is reported at the position
-- given the first time, by the path imported.
loadKey :: Monad m => SourcePos -> Text -> ModuleKey -> LoaderT m Linked
loadKey pos path key = gets (Map.lookup key) >>= \case
    Just loaded -> either refute pure loaded
    Nothing     -> do
                   loaded <- attempt load
                   modify (Map.insert key loaded)
                   either refute pure loaded
    where
    -- A primitive module has no file: it is its names, each the built-in implementing it. Any
    -- other bundled module is loaded once a run (see 'bundledLoaded'), a host's each compile.
    load
        | BundledModule name <- key, Just natives <- Map.lookup name primModules
            = pure Linked
                  { linkedModule  = emptyModule
                  , linkedPrelude = Nothing
                  , linkedImports = Map.empty
                  , linkedRoot    = L.Imported
                                        { L.importedPath      = name
                                        , L.importedRoot      = L.defaultEnv Nothing Map.empty emptyModule
                                        , L.importedExports   = Map.keysSet natives
                                        , L.importedNatives   = natives
                                        , L.importedReexports = Map.empty
                                        , L.importedFixities  = []      -- the built-ins' are always in scope
                                        }
                  }
        | BundledModule name <- key, Just (outcome, warnings) <- Map.lookup name bundledLoaded
            = tell warnings *> either refute pure outcome
        | otherwise
            = loadSource pos path key

    emptyModule = Module Map.empty Map.empty [] [] Set.empty []


-- Each bundled module loaded, once a run: read, made canonical, linted, its imports loaded and
-- it analysed and linked, with the warnings that gave. Its source is the compiler's, its prelude
-- ouro/prelude (or none, for ouro/prelude itself) and its imports bundled too, the roots being
-- reserved, so it loads the same in every compile, whatever the project. Lazy in its values, so a
-- module is loaded when first imported, never one that is not.
bundledLoaded :: Map.Map Text (Either (NonEmpty OuroError) Linked, [OuroWarning])
bundledLoaded = Lazy.mapWithKey (\name _ -> once name) bundled
    where
    once name = let path = name
                    pos  = initialPos (T.unpack name)
                    run  = runReaderT (loadSource pos path (BundledModule name)) bundledOnly
                in fst (runIdentity (runStateT (runWriterT (runValidateT run)) Map.empty))


-- A module from its source: read (once a run, for a bundled one), made canonical, linted, its
-- prelude and imports loaded, analysed and linked into its own root
loadSource :: Monad m => SourcePos -> Text -> ModuleKey -> LoaderT m Linked
loadSource pos path key = do
        found <- case key of
                     BundledModule name -> pure (maybe (Unreadable (T.unpack name) "It is not bundled.") (uncurry Found) (Map.lookup name bundled))
                     HostModule name    -> asks readModule >>= \reader -> fromBase (reader name)
        case found of
            Unreadable file reason
                -> refute (pure (OuroError pos (moduleUnreadable path (T.pack file) reason)))

            Found file source
                -> do
                   -- A bundled module's source is the compiler's, so it is read once a run
                   readHost <- asks readHostSource
                   let (warnings, outcome) = case key of
                                                 BundledModule name
                                                     | Just once <- Map.lookup name bundledRead -> once
                                                 _readNow                                       -> readHost file source
                   tell warnings
                   parsed <- either (refute . pure) pure outcome
                   -- Its imports loaded first, Canon never changing them, so its operator chains can
                   -- be grouped by the order its imports and it declare, before Canon meets them
                   (prelude, dependencies) <- (,) <$> preludeOf key
                                                  <*> local (\env -> env { importStack = key : importStack env })
                                                            (loadImports parsed)
                   let inScope = builtinFixities <> concatMap L.importedFixities (maybe [] pure prelude <> Map.elems dependencies)
                   either (refute . pure) pure (coherent inScope parsed)
                   grouped <- either (refute . pure) pure (groupModule inScope parsed)
                   let canonical                    = Canon.canonicalModule grouped
                       (typeRefusals, typeWarnings) = partitionEithers (LN.lintTypes canonical)
                   tell typeWarnings
                   tell (LN.lintPrelude prelude canonical)
                   -- The type errors the linter decides from what is written, with the analysis's
                   let (problems, accepted) = analyseModule prelude dependencies canonical
                       analysed             = canonical & acceptedCalls .~ accepted
                   traverse_ refute (NE.nonEmpty (lefts (LN.lintModule grouped) <> typeRefusals <> problems))
                   let linked = Linked
                                    { linkedModule  = analysed
                                    , linkedPrelude = prelude
                                    , linkedImports = dependencies
                                    , linkedRoot    = L.Imported
                                                          { L.importedPath      = path
                                                          , L.importedRoot      = L.defaultEnv prelude dependencies analysed
                                                          , L.importedExports   = Set.fromList (map (offeredName . fst) (analysed ^. exports))
                                                          , L.importedNatives   = Map.empty
                                                          , L.importedReexports = reexports dependencies analysed
                                                          , L.importedFixities  = analysed ^. fixities
                                                          }
                                    }
                   pure linked


-- A module's source, parsed: the warnings its parse gives, and the module, or the error that
-- stopped it. The type errors its lint decides are read once its operators are grouped.
readModuleSource :: FilePath -> Text -> ([OuroWarning], Either OuroError Module)
readModuleSource file source =
    case MLP.parseModule file source of
        Left err     -> ([], Left err)
        Right parsed -> (rights (LN.lintModule parsed), Right parsed)

-- Each bundled module read, once a run: its source is the compiler's own, so it reads the same
-- for every compile. Lazy in its values, so a module is read when first loaded, never one that is
-- not imported. The bundled modules are written in ML.
bundledRead :: Map.Map Text ([OuroWarning], Either OuroError Module)
bundledRead = Lazy.map (uncurry readModuleSource) bundled


-- The names a module re-exports, each with the import it comes from and its name there:
-- (export text/length) offers length, text's. The analysis has checked each names an export of
-- an import, so one that does not is left out.
reexports :: Map.Map Text L.Imported -> Module -> Map.Map Text (L.Imported, Text)
reexports dependencies m = Map.fromList
    [ (unqualified, (imported, unqualified))
    | (name, _) <- m ^. exports
    , Just (qualifier, unqualified) <- [splitQualified name]
    , Just imported                 <- [Map.lookup qualifier dependencies]
    ]


-- A key as it is shown, in an import cycle
keyText :: ModuleKey -> Text
keyText = \case
    BundledModule name -> name
    HostModule key     -> key


-- A read in the base monad: disk in the CLI, a map in the tests
fromBase :: Monad m => m a -> LoaderT m a
fromBase = lift . lift . lift . lift
