{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

-- A project on disk: a folder, the settings its package.ouro gives, if it has one, the modules
-- in the files under its :sources, and where its graphs are written. The compiler knows none
-- of this: it builds the modules it is given (Language.Ouroboros.Build), through the loader given to it.
module CLI.Project
( Collection (..)
, Package (..)
, Project (..)
, buildProject
, compileFile
, defaultPackage
, discoverModules
, fromProject
, fromRoots
, outputFile
, ouroVersion
, packageFileName
, projectOut
, projectRoot
, readCollections
, readPackage
, vendorFolderName
) where

import           CLI.Source                                     (readSource)
import           Control.Monad                                  (filterM)
import           Control.Monad.Validate                         (refute, runValidateT)
import           Control.Monad.Writer                           (runWriterT, tell)
import           Data.Char                                      (isDigit)
import           Data.Either                                    (partitionEithers)
import           Data.Foldable                                  (toList, traverse_)
import           Data.Function                                  ((&))
import           Data.Functor.Identity                          (runIdentity)
import           Data.List                                      (nub, sort, sortOn)
import           Data.List.NonEmpty                             (NonEmpty (..))
import qualified Data.List.NonEmpty                             as NE
import qualified Data.Map.Strict                                as Map
import qualified Data.Set                                       as Set
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Data.Version                                   (versionBranch)
import           Language.Ouroboros                             (CompilationResult (..), compileUsing, evaluateGraph)
import           Language.Ouroboros.Build                       (BuildResult (..), Graphs (..), buildModules)
import qualified Language.Ouroboros.Internal.Analysis.Lint      as LN
import qualified Language.Ouroboros.Internal.Canon              as Canon
import           Language.Ouroboros.Internal.Core.Error         (OuroError (..), OuroWarning (..))
import qualified Language.Ouroboros.Internal.Core.Json          as I
import           Language.Ouroboros.Internal.Core.Module        (Declaration (..), HigherExpression (..), Module,
                                                                 SomeFunction (..), exports, functionRegistry,
                                                                 graphRegistry)
import qualified Language.Ouroboros.Internal.Core.Value         as L
import           Language.Ouroboros.Internal.Diagnostic.Message (buildSettings, collectionOverlap, graphSelectionForm,
                                                                 importCase, invalidVersion, missingSourceFolder,
                                                                 nestedVendor, newerOuro, noPackageFunction,
                                                                 notPackageData, packageParameters, reservedCollection,
                                                                 reservedModule, reservedPackageName,
                                                                 reservedPackageNames, typeMismatch,
                                                                 unknownBuildSetting, unknownModule, moduleSpeltTwice,
                                                                 withBlurb)
import           Language.Ouroboros.Internal.Diagnostic.Monad   (CompilerM)
import           Language.Ouroboros.Internal.Pipeline.Loader    (LoadEnv (..), Lookup (..), Resolved (..), bundledOnly,
                                                                 bundledRoots, hostLoader, loadImports, loadPrelude,
                                                                 readModuleSource, runLoader)
import           Language.Ouroboros.Internal.Syntax.Fixity      (builtinFixities, coherent, groupModule)
import qualified Language.Ouroboros.Internal.Syntax.Parser      as MLP
import           Lens.Micro.Platform                            ((^.))
import           Paths_ouro                                     (version)
import           System.Directory                               (canonicalizePath, doesDirectoryExist, doesFileExist,
                                                                 listDirectory)
import           System.FilePath                                (dropExtension, dropTrailingPathSeparator,
                                                                 equalFilePath, joinPath, makeRelative, normalise,
                                                                 splitDirectories, takeDirectory, takeExtension,
                                                                 takeFileName, (<.>), (</>))
import           Text.Megaparsec                                (SourcePos, initialPos)


-- The name of a project's settings file, in the project's folder
packageFileName :: FilePath
packageFileName = "package.ouro"


-- A project's settings. Its folders are as written, relative to the project's folder.
data Package = Package
    { packageSources :: FilePath      -- The source folder, "." when not given
    , packageOutputs :: FilePath      -- Where the graphs are written, "out" when not given
    , packageGraphs  :: Maybe [Text]  -- The graphs built, as module/graph, every one when not given
    , packagePrelude :: Maybe Text    -- The prelude its modules see, ouro/prelude when not given
    , packageAt      :: SourcePos     -- The package function, where its settings are reported
    } deriving (Show, Eq)


-- The settings of a project without a package.ouro: its folder is its source folder
defaultPackage :: FilePath -> Package
defaultPackage dir = Package "." "out" Nothing Nothing (initialPos (normalise (dir </> packageFileName)))


-- This compiler's version, as ouro is written: 0.10.0.0
ouroVersion :: Text
ouroVersion = T.intercalate "." (map (T.pack . show) (versionBranch version))


-- A project: its folder, and its settings
data Project = Project
    { projectDir     :: FilePath
    , projectPackage :: Package
    } deriving (Show, Eq)


-- A project's source folder
projectRoot :: Project -> FilePath
projectRoot project = normalise (projectDir project </> packageSources (projectPackage project))


-- Where a project's graphs are written
projectOut :: Project -> FilePath
projectOut project = normalise (projectDir project </> packageOutputs (projectPackage project))


-- Reads a package.ouro: parsed and evaluated as a module is, but it holds one document,
-- let package : Document = …, whose value is checked against the settings' schema. It can import
-- the bundled modules, and only them. Every error is reported, with the warnings found on the way.
readPackage :: FilePath -> Text -> ([OuroWarning], Either (NonEmpty OuroError) Package)
readPackage file source = swap (runIdentity (runWriterT (runValidateT readIt)))
    where
    swap (result, warnings) = (warnings, result)

    readIt :: CompilerM Package
    readIt = do
             parsed              <- either (refute . pure) pure (MLP.parseModule file source)
             -- Its imports loaded first, so its operator chains are grouped by the order in
             -- scope, as a module's are
             (prelude, imported) <- runLoader bundledOnly ((,) <$> loadPrelude <*> loadImports parsed)
             let inScope = builtinFixities <> concatMap L.importedFixities (prelude : Map.elems imported)
             either (refute . pure) pure (coherent inScope parsed)
             grouped             <- either (refute . pure) pure (groupModule inScope parsed)
             -- Its lints' warnings told, and the type errors they decide from what is written raised
             let (caseRefusals, caseWarnings) = partitionEithers (LN.lintModule grouped)
                 canonical                    = Canon.canonicalModule grouped
                 (typeRefusals, typeWarnings) = partitionEithers (LN.lintTypes canonical)
             tell (caseWarnings <> typeWarnings)
             traverse_ refute (NE.nonEmpty (caseRefusals <> typeRefusals))
             package             <- either refute pure (packageDocument file canonical)
             let pos = case package of
                           Graph at _ _ -> at
             -- Its value is the document's, evaluated as any document is, with ouro/prelude: the
             -- project's own prelude is one of the settings it holds
             value               <- either refute pure (evaluateGraph (Just prelude) imported canonical package)
             either refute pure (settings pos value)


-- package.ouro's one document, package: anything else it defines is an error
packageDocument :: FilePath -> Module -> Either (NonEmpty OuroError) (HigherExpression 'GraphExpr)
packageDocument file m =
    case (NE.nonEmpty (sortOn errPos (others <> unnamed)), Map.lookup "package" documents) of
        (Nothing, Just package) -> Right package
        (Just errs, _)          -> Left errs
        (Nothing, Nothing)      -> Left (pure (OuroError (initialPos file) (noPackageFunction Nothing)))
    where
    functions = m ^. functionRegistry
    documents = m ^. graphRegistry

    -- Every definition but the package document, by where it is: its name, and a function's
    -- parameters
    defined = sortOn (\(pos, _, _) -> pos)
                     ( [ (pos, name, Nothing) | Graph pos name _ <- Map.elems documents, name /= "package" ]
                    <> [ (pos, name, Just params) | SomeFunction (Function _ pos name _ params _ _) <- Map.elems functions ] )

    others = [ OuroError pos (notPackageData "an export") | (_, pos) <- m ^. exports ]
          <> [ OuroError pos (reservedPackageName name) | (pos, name, _) <- defined, name `elem` reservedPackageNames ]
          <> [ OuroError pos (notPackageData (maybe "a document" (const "a function") params)) | (pos, _, params) <- extra ]

    unreserved = [ d | d@(_, name, _) <- defined, name `notElem` reservedPackageNames ]
    named (_, name, _) = name == "package"

    -- Without a document named package: package written as a function, a constant not typed
    -- Document or one taking parameters, is said to be one; else the first definition is
    -- reported as misnamed, and any others as other definitions
    (unnamed, extra) = case (Map.member "package" documents, filter named unreserved) of
                           (True, _)
                               -> ([], unreserved)
                           (False, (pos, _, Just params) : _)
                               -> ([OuroError pos (notADocument params)], filter (not . named) unreserved)
                           (False, _)
                               -> case unreserved of
                                      (pos, name, _) : rest -> ([OuroError pos (noPackageFunction (Just name))], rest)
                                      []                    -> ([], [])

    notADocument = \case
        []     -> noPackageFunction (Just "package")
        params -> packageParameters (length params)


-- The package function's value against the settings' schema: a record of known settings,
-- none required, so (make record) is every default. Every setting that is wrong is reported,
-- at the function.
settings :: SourcePos -> L.Expr -> Either (NonEmpty OuroError) Package
settings pos = \case
    L.Record pairs        -> fromPairs pairs
    other
        -> Left (pure (mismatch "a Record" other
                         "The package's value is a record of settings, as in let package : Document = (sources = \"src\")."))
    where
    fromPairs pairs =
        let setting key = lookup key pairs
            unknown     = [ at (unknownOrRenamed key) | (key, _) <- pairs, key `notElem` buildSettings ]
            sources     = maybe (Right ".") (fmap T.unpack . text "sources") (setting "sources")
            outputs     = maybe (Right "out") (fmap T.unpack . text "outputs") (setting "outputs")
            graphs      = maybe (Right Nothing) (fmap Just . graphNames) (setting "documents")
            needed      = maybe (Right ()) (\value -> text "ouro" value >>= ouro) (setting "ouro")
            -- :prelude is a module, whose names its modules see unqualified in ouro/prelude's place
            prelude     = maybe (Right Nothing) (fmap Just . text "prelude") (setting "prelude")
        in case NE.nonEmpty (unknown <> problems sources <> problems outputs <> problems graphs <> problems needed <> problems prelude) of
               Just errs -> Left errs
               Nothing   -> Package <$> sources <*> outputs <*> graphs <*> prelude <*> pure pos

    at = OuroError pos

    -- graphs, documents' old name, is refused naming it
    unknownOrRenamed = \case
        "graphs" -> unknownBuildSetting "graphs"
                    & withBlurb "graphs is now documents: documents = [ \"module/document\" ]."
        key      -> unknownBuildSetting key

    problems = either toList (const [])

    text key = \case
        L.Primitive (I.String t) -> Right t
        other                    -> Left (pure (mismatch "string" other ("The package setting :" <> key <> " is a String.")))

    -- :documents is an Array of documents, each written module/document, even when it names one
    graphNames = \case
        L.Array elements
            -> let checked = [ text ("documents[" <> T.pack (show i) <> "]") element | (i, element) <- zip [0 :: Int ..] elements ]
               in case NE.nonEmpty (concatMap problems checked) of
                      Just errs -> Left errs
                      Nothing   -> sequence checked
        other
            -> Left (pure (mismatch "an Array of string" other
                             "The package setting documents is an Array of documents, as in [ \"people/person\" ], even when it names one."))

    -- :ouro is the version of Ouro the project needs: no newer than this compiler
    ouro written = case traverse number (T.splitOn "." written) of
        Nothing     -> Left (pure (at (invalidVersion written)))
        Just needed -> let have   = versionBranch version
                           width  = max (length needed) (length have)
                           padded = take width . (<> repeat 0)
                       in case padded needed > padded have of
                              True  -> Left (pure (at (newerOuro written ouroVersion)))
                              False -> Right ()
        where
        number part = case (T.null part, T.all isDigit part) of
                          (False, True) -> Just (read (T.unpack part) :: Int)
                          _other        -> Nothing

    mismatch expected actual blurb = typeMismatch expected (L.humanReadableType actual) & withBlurb blurb & at


-- The modules under a project's source folder, each with its file, by name. A module's name is
-- its path under the folder, written with '/'. Skipped: hidden folders (.git, .jj), the outputs
-- folder, the vendor folder, every package.ouro, and every folder holding one, which is a
-- project of its own. Folders are compared as they are on disk, so a source folder written
-- through .. still skips the outputs. A source folder that does not exist has none, which the
-- build reports.
discoverModules :: Project -> IO [(Text, FilePath)]
discoverModules project = do
    let root = projectRoot project
    exists  <- doesDirectoryExist root
    skipped <- traverse canonicalizePath [projectOut project, normalise (projectDir project </> vendorFolderName)]
    files   <- case exists of
                   True  -> walk skipped root
                   False -> pure []
    -- A module is named as ML spells it, a hyphen in its file's name read as _: test-ml.ouro is
    -- the module test_ml, as -t and an import write it
    pure (sortOn fst [ (moduleFile (moduleName root file), file) | file <- files ])
    where
    walk skipped dir = do
        entries <- map (dir </>) . filter (not . hidden) <$> listDirectory dir
        dirs    <- filterM doesDirectoryExist entries
        let files = [ entry | entry <- entries, entry `notElem` dirs, takeExtension entry == ".ouro", takeFileName entry /= packageFileName ]
        kept    <- filterM (built skipped) dirs
        nested  <- traverse (walk skipped) kept
        pure (files <> concat nested)

    built skipped dir = do
        canonical <- canonicalizePath dir
        project'  <- doesFileExist (dir </> packageFileName)
        pure (not (any (equalFilePath canonical) skipped) && not project')

    moduleName root file = T.intercalate "/" (map T.pack (splitDirectories (dropExtension (makeRelative root file))))


-- A file or folder whose name starts with a dot, as .git and .jj
hidden :: FilePath -> Bool
hidden = \case
    '.' : _ -> True
    _other  -> False


-- The folder of a project's vendored libraries, beside its package.ouro
vendorFolderName :: FilePath
vendorFolderName = "vendor"


-- A vendored library, a folder of vendor/: its name, which its modules are imported by, its
-- folder, and its source folder, its own package.ouro's :sources or else its folder
data Collection = Collection
    { collectionName :: Text
    , collectionDir  :: FilePath
    , collectionRoot :: FilePath
    } deriving (Show, Eq)


-- The vendored libraries of a project, by name, with the warnings and errors found reading
-- them: a folder named after a bundled one (BLD0011), a library with a vendor/ of its own
-- (BLD0012), its package.ouro's errors, and a source folder that does not exist. A library
-- with an error is not among them. A package.ouro that cannot be read is a message.
readCollections :: FilePath -> IO (Either Text ([OuroWarning], [OuroError], [Collection]))
readCollections dir = do
    let vendor = normalise (dir </> vendorFolderName)
    exists  <- doesDirectoryExist vendor
    names   <- case exists of
                   True  -> filter (not . hidden) . sort <$> (listDirectory vendor >>= filterM (doesDirectoryExist . (vendor </>)))
                   False -> pure []
    results <- traverse (readCollection vendor) names
    pure $ (\read' -> (concat [ ws | (ws, _, _) <- read' ], concat [ errs | (_, errs, _) <- read' ], [ c | (_, _, Just c) <- read' ]))
           <$> sequence results
    where
    readCollection vendor name = do
        let folder = vendor </> name
            text   = T.pack name
        nested <- doesDirectoryExist (folder </> vendorFolderName)
        case (text `Set.member` bundledRoots, nested) of
            (True, _)
                -> pure (Right ([], [OuroError (initialPos folder) (reservedCollection text)], Nothing))
            (False, True)
                -> pure (Right ([], [OuroError (initialPos (folder </> vendorFolderName)) (nestedVendor text)], Nothing))
            (False, False)
                -> readPackageIn folder >>= \case
                       Left message              -> pure (Left message)
                       Right (ws, Left errs)     -> pure (Right (ws, toList errs, Nothing))
                       Right (ws, Right package) -> do
                           let root = normalise (folder </> packageSources package)
                           rootExists <- doesDirectoryExist root
                           pure $ Right $ case rootExists of
                               True  -> (ws, [], Just (Collection text folder root))
                               False -> (ws, [OuroError (packageAt package) (missingSourceFolder (T.pack (packageSources package)) (T.pack root))], Nothing)


-- Every collection name that is also a top-level folder or module of a source root, an error
-- wherever it is, imported or not: (import tate/…) must never have two meanings
overlaps :: [Text] -> FilePath -> IO [OuroError]
overlaps names root = do
    exists  <- doesDirectoryExist root
    entries <- case exists of
                   True  -> filter (not . hidden) <$> listDirectory root
                   False -> pure []
    named   <- traverse (\entry -> (,) entry <$> doesDirectoryExist (root </> entry)) entries
    pure [ OuroError (initialPos (root </> entry)) (collectionOverlap name (T.pack (dropTrailingPathSeparator root)))
         | (entry, isFolder) <- named
         , let name = case isFolder of
                          True  -> T.pack entry
                          False -> T.pack (dropExtension entry)
         , isFolder || takeExtension entry == ".ouro"
         , name `elem` names ]


-- The settings of the project or library in a folder: its package.ouro's, or the defaults
-- when it has none. A package.ouro that cannot be read is a message.
readPackageIn :: FilePath -> IO (Either Text ([OuroWarning], Either (NonEmpty OuroError) Package))
readPackageIn dir = do
    let file = normalise (dir </> packageFileName)
    exists <- doesFileExist file
    case exists of
        False -> pure (Right ([], Right (defaultPackage dir)))
        True  -> readSource file >>= \case
                     Left  err    -> pure (Left err)
                     Right source -> pure (Right (readPackage file source))


-- Modules in the files of a project and its vendored libraries. An import resolves by its first
-- segment: a collection's name reads the module from that library's source folder, and any
-- other path reads it from the source folder of the importing module's own library, the
-- project's for the project's modules. A module's key is its file, as spelt on disk, relative
-- to the project's folder, so a file is loaded once however it is reached. An import spelt in
-- another case than its file is refused (BLD0014), since only some file systems would find it.
-- Every file is ML, and named as ML names a module, snake_case.
fromProject :: FilePath -> FilePath -> [Collection] -> Maybe (SourcePos, Text) -> IO (LoadEnv IO)
fromProject dir root collections prelude = do
    home <- canonicalizePath dir
    -- The project's own modules see its prelude; a vendored library's see ouro/prelude, so that
    -- a library never depends on the project that vendors it
    pure (hostLoader (resolver home) reader)
        { projectPrelude     = prelude
        , seesProjectPrelude = not . vendored
        , readHostSource     = readModuleSource
        }
    where
    resolver home importer imported = do
        let path                 = moduleFile imported
            (base, prefix, rest) = locate importer path
            -- The file as the module is named, test_ml.ouro, else with its hyphens, test-ml.ouro
            spellings            = nub [ splitDirectories (T.unpack r <.> "ouro") | r <- [rest, T.replace "_" "-" rest] ]
            fileOf written'      = normalise (joinPath (base : written'))
        present <- filterM (doesFileExist . fileOf) spellings
        case present of
            []          -> pure (Missing (take 1 (map fileOf spellings)))
            written : _ -> do
                let file = fileOf written
                canonical <- canonicalizePath file
                let spelt = reverse (take (length written) (reverse (splitDirectories canonical)))
                pure $ case spelt == written of
                    True  -> Resolved (T.pack (makeRelative home canonical))
                    False -> Rejected (importCase path (T.intercalate "/" (prefix <> map T.pack (splitDirectories (dropExtension (joinPath spelt))))))

    reader key = let file = normalise (dir </> T.unpack key)
                 in either (Unreadable file) (Found file) <$> readSource file

    byName = [ (collectionName c, c) | c <- collections ]

    vendored key = case splitDirectories (T.unpack key) of
        v : _ : _ -> v == vendorFolderName
        _other    -> False

    -- The folder an import is read from, the collection it names, if any, and the rest of its path
    locate importer path =
        case T.breakOn "/" path of
            (first, slashRest) | not (T.null slashRest), Just c <- lookup first byName
                -> (collectionRoot c, [first], T.drop 1 slashRest)
            _other
                -> (ownRoot importer, [], path)

    -- The source folder of the library the importing module is in: a key under vendor/<name>/ is
    -- a module of that collection, any other one the project's
    ownRoot = \case
        Just key | v : name : _ <- splitDirectories (T.unpack key), v == vendorFolderName, Just c <- lookup (T.pack name) byName
            -> collectionRoot c
        _other
            -> root


-- Modules in files under source roots, the importing file's directory or a project's :sources:
-- (import a/b) reads root/a/b.ouro, and its key is its path, a/b. A module in more than one
-- root is ambiguous, never the first root's. A path is normalised, so one written with / on
-- Windows is shown with one kind of separator. Every file is ML, and named in snake_case.
fromRoots :: [FilePath] -> LoadEnv IO
fromRoots roots = (hostLoader resolver reader) { readHostSource = readModuleSource }
    where
    resolver _importer imported = do
        let path = moduleFile imported
        found <- existing path
        pure $ case found of
            [_file] -> Resolved path
            []      -> Missing (candidates path)
            _many   -> Ambiguous found

    reader key = existing key >>= \case
        [file] -> either (Unreadable file) (Found file) <$> readSource file
        _other -> pure (Unreadable (T.unpack key <> ".ouro") "Its file was moved or deleted while the build ran.")

    candidates path = nub [ normalise (root </> T.unpack path <.> "ouro") | root <- roots ]
    existing        = filterM doesFileExist . candidates


-- A module's path as its file is named, snake_case, linked_art/base: the compiler spells it
-- inside in kebab-case, linked-art/base, until names are kept as ML writes them
moduleFile :: Text -> Text
moduleFile = T.replace "-" "_"


-- Where a graph of a module is written: out/<module>/<graph>.json
outputFile :: FilePath -> Text -> Text -> FilePath
outputFile out name graph = out </> joinPath (map T.unpack (T.splitOn "/" name)) </> T.unpack graph <.> "json"


-- Builds the project in a folder: the documents chosen, by -t, else by :documents, else every document
-- of every module under its :sources, to <outputs>/<module>/<graph>.json; only the chosen
-- graphs' modules, and what they import, are compiled. Its vendored libraries are read, and
-- their modules compiled only when imported. A module under a bundled folder, std or aat, is an
-- error, and is not built; nor is one under a folder named after a collection, which the overlap
-- reports. A folder that does not exist, or a package.ouro that cannot be read, is a message,
-- since there is no source to show an error in. A document chosen by -t that is wrong is reported
-- at the argument, "-t people/persn".
buildProject :: FilePath -> [Text] -> IO (Either Text (BuildResult FilePath))
buildProject dir requested = doesDirectoryExist dir >>= \case
    False -> pure (Left ("No folder " <> T.pack dir <> ": ouro build builds the project in a folder."))
    True  -> readPackageIn dir >>= \case
        Left message                    -> pure (Left message)
        Right (warnings, Left errs)     -> pure (Right (BuildFailure warnings errs))
        Right (warnings, Right package) -> readCollections dir >>= \case
            Left message                             -> pure (Left message)
            Right (cWarnings, cErrors, collections) -> Right <$> build (warnings <> cWarnings) cErrors collections (Project dir package)
    where
    build warnings cErrors collections project = do
        let package = projectPackage project
            root    = projectRoot project
        rootExists  <- doesDirectoryExist root
        found       <- discoverModules project
        overlapping <- concat <$> traverse (overlaps (map collectionName collections)) (root : map collectionRoot collections)
        loader      <- fromProject dir root collections ((packageAt package,) <$> packagePrelude package)
        let firstSegment name  = T.takeWhile (/= '/') name
            -- A module's name is its file's, snake_case; a bundled root's is the compiler's, kebab-case
            isReserved name    = T.replace "_" "-" (firstSegment name) `Set.member` bundledRoots
            isCollection name  = T.isInfixOf "/" name && firstSegment name `elem` map collectionName collections
            absent    = [ OuroError (packageAt package) (missingSourceFolder (T.pack (packageSources package)) (T.pack root)) | not rootExists ]
            reserved  = [ OuroError (initialPos file) (reservedModule name) | (name, file) <- found, isReserved name ]
            -- Two files naming one module, test-ml.ouro and test_ml.ouro, are neither built
            filesOf   = Map.fromListWith (flip (<>)) [ (name, [file]) | (name, file) <- found ]
            twice     = [ OuroError (initialPos first) (moduleSpeltTwice name (map T.pack files))
                        | (name, files@(first : _ : _)) <- Map.toList filesOf ]
            spelt     = [ name | (name, _ : _ : _) <- Map.toList filesOf ]
            buildable = [ (name, file) | (name, file) <- found, not (isReserved name), not (isCollection name), name `notElem` spelt ]
            (wrong, modules) = case (requested, packageGraphs package) of
                (_ : _, _)       -> select buildable [ (initialPos ("-t " <> T.unpack g), g) | g <- requested ]
                ([], Just names) -> select buildable [ (packageAt package, g) | g <- names ]
                ([], Nothing)    -> ([], [ (initialPos file, name, AllGraphs) | (name, file) <- buildable ])
        built <- fmap (uncurry (outputFile (projectOut project)))
                     <$> buildModules loader modules
        pure $ case (built, NE.nonEmpty (absent <> reserved <> twice <> cErrors <> overlapping <> wrong)) of
                   (BuildSuccess ws _, Just errs)     -> BuildFailure (warnings <> ws) errs
                   (BuildSuccess ws outputs, Nothing) -> BuildSuccess (warnings <> ws) outputs
                   (BuildFailure ws errs, extra)      -> BuildFailure (warnings <> ws) (maybe errs (<> errs) extra)


-- The modules a build compiles for the graphs chosen, each written module/graph, with the
-- graphs named of each, in the order of the modules' names. A choice not written so (BLD0018),
-- or of a module the project does not build (BLD0017, with the closest module), is reported at
-- the position given with it. A graph its module does not have is the build's to report.
select :: [(Text, FilePath)] -> [(SourcePos, Text)] -> ([OuroError], [(SourcePos, Text, Graphs)])
select buildable chosen = (errors, modules)
    where
    names  = map fst buildable
    parsed = [ (pos, selection, split selection) | (pos, selection) <- chosen ]

    -- module/graph, split at its last '/', both sides non-empty: the module as its file is named,
    -- the graph as ML names it, people/object_0, read into the compiler's spelling, object-0
    split selection = case T.breakOnEnd "/" selection of
        (prefix, graph) | not (T.null (T.dropEnd 1 prefix)), not (T.null graph) -> Just (moduleFile (T.dropEnd 1 prefix), T.replace "_" "-" graph)
        _other                                                                   -> Nothing

    errors = [ OuroError pos (graphSelectionForm selection) | (pos, selection, Nothing) <- parsed ]
          <> [ OuroError pos (unknownModule selection name names) | (pos, selection, Just (name, _)) <- parsed, name `notElem` names ]

    byModule = Map.fromListWith (flip (<>)) [ (name, [graph]) | (_, _, Just (name, graph)) <- parsed ]
    modules  = [ (initialPos file, name, OnlyGraphs (nub graphs)) | (name, file) <- buildable, Just graphs <- [Map.lookup name byModule] ]


-- Compiles a file on disk: it imports the modules in files beside it, a/b.ouro for (import a/b),
-- and the bundled ones. An import of std/… or aat/… is always the bundled module.
compileFile :: FilePath -> String -> Text -> IO CompilationResult
compileFile path = compileUsing (fromRoots [takeDirectory path]) path
