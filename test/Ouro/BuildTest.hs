{-# LANGUAGE GADTs #-}

module Ouro.BuildTest
( builds
, chosenGraphs
) where

import           Data.Functor.Identity                       (Identity, runIdentity)
import qualified Data.Map.Strict                             as Map
import           Data.Text                                   (Text)
import qualified Data.Text                                   as T
import           Hedgehog
import           Language.Ouroboros.Build                    (BuildResult (..), Graphs (..), buildModules)
import           Language.Ouroboros.Internal.Pipeline.Loader (LoadEnv (..), fromSources, readModuleSource)
import           Text.Megaparsec                             (initialPos)
import           Utils                                       (errorText, outputsAre, warningText)


-- Every graph of every module, keyed by its module and name, or nothing at all. Where a graph
-- is written is the host's (the CLI's tests).
builds :: Group
builds = Group "Builds: every graph of every module"
    [ ("every graph, by module and name",           buildsTo [("a", "let x : Document =\n  r = 1\nlet y : Document =\n  r = 2\n"), ("lib/b", "let z : Document =\n  r = 3\n")]
                                                             [(("a", "x"), "{\"r\":1}"), (("a", "y"), "{\"r\":2}"), (("lib/b", "z"), "{\"r\":3}")])
    , ("a module of functions writes nothing",      buildsTo [("helpers", "export f\nlet f = 1\n"), ("main", "import helpers\nlet g : Document =\n  r = helpers/f\n")]
                                                             [(("main", "g"), "{\"r\":1}")])
    , ("one failing graph fails the build",         buildFailsWith [("good", "let g : Document =\n  r = 1\n"), ("bad", "let g : Document =\n  r = 1 / 0\n")] ["A non-zero Number divisor"])
    , ("every failing module is reported",          buildFailsTimes 2 [("one", "let g : Document =\n  r = 1 / 0\n"), ("two", "let g : Document =\n  r = 2 / 0\n"), ("fine", "let g : Document =\n  r = 1\n")])
    , ("a module imported by many warns once",      buildWarnsTimes 1 "badName" [("badly-named", "export badName\nlet badName = 1\n"), ("one", "import badly_named\nlet g : Document =\n  r = badly_named/badName\n"), ("two", "import badly_named\nlet g : Document =\n  r = badly_named/badName\n")])
    , ("an import cycle among modules",             buildFailsWith [("a", "import b\nexport f\nlet f = 1\n"), ("b", "import a\nexport f\nlet f = 2\n")] ["ImportCycle"])
      -- A module that fails is reported once, however many modules reach it (gap 40, fixed)
    , ("is reported once",                          buildFailsTimes 1 [("main", "import a\nlet g : Document =\n  r = a/f\n"), ("a", "import b\nexport f\nlet f = 1\n"), ("b", "import a\nexport f\nlet f = 2\n")])
    , ("named by its own modules, not the one built", chosenFailsWith [("main", "import a\nlet g : Document =\n  r = a/f\n"), ("a", "import b\nexport f\nlet f = 1\n"), ("b", "import a\nexport f\nlet f = 2\n")] [("main", AllGraphs)]
                                                             ["cyclePath = [\"a\",\"b\",\"a\"]"])
    , ("a module imported by many fails once",      buildFailsTimes 1 [("main", "import bad\nimport other\nlet g : Document =\n  r = other/f\n"), ("other", "import bad\nexport f\nlet f = 1\n"), ("bad", "let g : Document =\n  r = \"open\n")])
      -- Every module built is analysed, its functions no graph calls too
    , ("a function no graph calls is checked",      buildFailsWith [("a", "let f = nope\nlet g : Document =\n  r = 1\n")] ["variableName = \"nope\""])
    ]


-- The graphs a build compiles, by module: every one, or those named
chosenGraphs :: Group
chosenGraphs = Group "Builds: the graphs chosen"
    [ ("only the graphs named",                     chosenTo [("a", "let x : Document =\n  r = 1\nlet y : Document =\n  r = 2\n")] [("a", OnlyGraphs ["y"])]
                                                             [(("a", "y"), "{\"r\":2}")])
    , ("in the order named",                        chosenTo [("a", "let x : Document =\n  r = 1\nlet y : Document =\n  r = 2\n")] [("a", OnlyGraphs ["y", "x"])]
                                                             [(("a", "y"), "{\"r\":2}"), (("a", "x"), "{\"r\":1}")])
    , ("a graph not named is not compiled",         chosenTo [("a", "let x : Document =\n  r = 1\nlet bad : Document =\n  r = 1 / 0\n")] [("a", OnlyGraphs ["x"])]
                                                             [(("a", "x"), "{\"r\":1}")])
    , ("a graph its module lacks suggests the closest", chosenFailsWith [("a", "let x : Document =\n  r = 1\nlet person : Document =\n  r = 2\n")] [("a", OnlyGraphs ["persn"])]
                                                             ["trgtGraph = \"persn\"", "suggestedGraph = \"person\""])
    , ("a module with no graphs has none to name",  chosenFailsWith [("a", "export f\nlet f = 1\n")] [("a", OnlyGraphs ["g"])] ["NoCompilationTarget"])
    ]


-- Modules in memory, each read as ML
inMemory :: [(Text, Text)] -> LoadEnv Identity
inMemory modules = (fromSources (Map.fromList modules)) { readHostSource = readModuleSource }

-- Modules in memory, each built: (path, source). Each graph is keyed by its module and name.
buildInMemory :: [(Text, Text)] -> BuildResult (Text, Text)
buildInMemory modules = runIdentity (buildModules (inMemory modules) [ (initialPos (T.unpack path <> ".ouro"), path, AllGraphs) | (path, _) <- modules ])

buildsTo :: [(Text, Text)] -> [((Text, Text), Text)] -> Property
buildsTo modules expected = withTests 1 . property $ outputsAre expected (buildInMemory modules)

buildFailsWith :: [(Text, Text)] -> [Text] -> Property
buildFailsWith modules messages = withTests 1 . property $
    case buildInMemory modules of
        BuildFailure _ errs -> annotate (show errs) >> assert (any (\err -> all (`T.isInfixOf` errorText err) messages) errs)
        BuildSuccess _ outs -> annotate (show (map fst outs)) >> failure

buildFailsTimes :: Int -> [(Text, Text)] -> Property
buildFailsTimes times modules = withTests 1 . property $
    case buildInMemory modules of
        BuildFailure _ errs -> annotate (show errs) >> length errs === times
        BuildSuccess _ outs -> annotate (show (map fst outs)) >> failure

-- Modules in memory, the graphs named of each built
chosenInMemory :: [(Text, Text)] -> [(Text, Graphs)] -> BuildResult (Text, Text)
chosenInMemory modules chosen = runIdentity (buildModules (inMemory modules) [ (initialPos (T.unpack path <> ".ouro"), path, graphs) | (path, graphs) <- chosen ])

chosenTo :: [(Text, Text)] -> [(Text, Graphs)] -> [((Text, Text), Text)] -> Property
chosenTo modules chosen expected = withTests 1 . property $ outputsAre expected (chosenInMemory modules chosen)

chosenFailsWith :: [(Text, Text)] -> [(Text, Graphs)] -> [Text] -> Property
chosenFailsWith modules chosen messages = withTests 1 . property $
    case chosenInMemory modules chosen of
        BuildFailure _ errs -> annotate (show errs) >> assert (any (\err -> all (`T.isInfixOf` errorText err) messages) errs)
        BuildSuccess _ outs -> annotate (show (map fst outs)) >> failure

buildWarnsTimes :: Int -> Text -> [(Text, Text)] -> Property
buildWarnsTimes times message modules = withTests 1 . property $
    case buildInMemory modules of
        BuildSuccess warnings _ -> annotate (show warnings) >> length (filter (T.isInfixOf message . warningText) warnings) === times
        BuildFailure _ errs     -> annotate (show errs) >> failure
