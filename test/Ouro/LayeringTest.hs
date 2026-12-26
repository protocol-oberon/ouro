module Ouro.LayeringTest
( layering
) where

import           Control.Monad    (forM)
import           Data.List        (sort)
import           Data.Maybe       (mapMaybe)
import           Data.Text        (Text)
import qualified Data.Text        as T
import qualified Data.Text.IO     as TIO
import           Hedgehog
import           System.Directory (doesDirectoryExist, listDirectory)
import           System.FilePath  (dropExtension, makeRelative, splitDirectories, takeExtension, (</>))


-- The compiler's modules in the order a compile runs, lowest first: a module imports its own
-- subsystem or a lower one, never a higher (the note, /The compiler's modules/). The two public
-- modules sit above every subsystem.
order :: [Text]
order =
    [ "Base", "Core", "Types", "Diagnostic", "Modules", "Read", "Syntax", "Canon", "Analysis", "Eval", "Render"
    , "Pipeline", "Public" ]


-- The imports against the order, each the analysis asking the evaluator what exists. The list
-- may only shrink: an edge that goes away must leave it, so that it never hides a new one. Each
-- goes with the refactor named beside it.
exceptions :: [(Text, Text)]
exceptions =
    -- The names in scope unimported: one resolver (the compiler's audit, item 1)
    [ ("Language.Ouroboros.Internal.Analysis",      "Language.Ouroboros.Internal.Eval.Prelude")
    , ("Language.Ouroboros.Internal.Analysis.Lint", "Language.Ouroboros.Internal.Eval.Prelude")
      -- The primitives' names, read off their implementations: built-ins typed in Haskell
    , ("Language.Ouroboros.Internal.Analysis.Lint", "Language.Ouroboros.Internal.Eval.Builtins")
      -- Singletons, read off the checker: built-ins typed in Haskell, or the lattice taking them
    , ("Language.Ouroboros.Internal.Analysis",      "Language.Ouroboros.Internal.Eval.Check")
    , ("Language.Ouroboros.Internal.Analysis.Lint", "Language.Ouroboros.Internal.Eval.Check")
    ]


layering :: Group
layering = Group "Layering: the compiler's modules in the order a compile runs"
    [ ("every module is in a subsystem of the order", inSource $ \modules ->
          [ m | (m, _) <- modules, subsystemOf m `notElem` map Just order ] === [])
    , ("no module imports a later subsystem",         inSource $ \modules ->
          against modules === [])
    , ("every exception is an import still made",     inSource $ \modules ->
          [ e | e <- exceptions, e `notElem` edges modules ] === [])
    , ("no child imports its subsystem's entry",      inSource $ \modules ->
          [ (m, i) | (m, i) <- edges modules, i `isEntryOf` m ] === [])
      -- The check itself: a type importing the evaluator is caught, an exception is not
    , ("an edge against the order is caught",         withTests 1 . property $
          against [("Language.Ouroboros.Internal.Core.Type", ["Language.Ouroboros.Internal.Eval.Engine"])]
              === [("Language.Ouroboros.Internal.Core.Type", "Language.Ouroboros.Internal.Eval.Engine")])
    , ("an exception is not",                         withTests 1 . property $
          against [("Language.Ouroboros.Internal.Analysis", ["Language.Ouroboros.Internal.Eval.Prelude"])] === [])
    ]


-- The library's modules, each with the compiler's modules it imports, read from src/
inSource :: ([(Text, [Text])] -> PropertyT IO ()) -> Property
inSource judge = withTests 1 . property $ evalIO (modulesIn "src") >>= judge


modulesIn :: FilePath -> IO [(Text, [Text])]
modulesIn root = do
    files <- haskellFiles root
    forM (sort files) $ \file -> do
        source <- TIO.readFile file
        pure (moduleName (makeRelative root file), mapMaybe importOf (T.lines source))


haskellFiles :: FilePath -> IO [FilePath]
haskellFiles dir = do
    entries <- map (dir </>) <$> listDirectory dir
    concat <$> forM entries (\entry -> do
        isDir <- doesDirectoryExist entry
        case isDir of
            True  -> haskellFiles entry
            False -> pure [ entry | takeExtension entry == ".hs" ])


-- src/Language/Ouroboros/Internal/Core/Type.hs is Language.Ouroboros.Internal.Core.Type
moduleName :: FilePath -> Text
moduleName = T.intercalate "." . map T.pack . splitDirectories . dropExtension


-- The module an import line names, if it is one of the compiler's
importOf :: Text -> Maybe Text
importOf = named . T.words
    where
    named = \case
        "import" : "qualified" : name : _ | compilers name -> Just name
        "import" : name : _               | compilers name -> Just name
        _                                                  -> Nothing
    compilers name = name == "Language.Ouroboros" || "Language.Ouroboros." `T.isPrefixOf` name


edges :: [(Text, [Text])] -> [(Text, Text)]
edges modules = [ (m, i) | (m, imports) <- modules, i <- imports ]


-- Every import from a later subsystem than its module's, but the exceptions
against :: [(Text, [Text])] -> [(Text, Text)]
against modules =
    [ (m, i) | (m, i) <- edges modules, rank i > rank m, (m, i) `notElem` exceptions ]
    where
    rank name = lookup (subsystemOf name) (zip (map Just order) [0 :: Int ..])


-- Language.Ouroboros.Internal.Core.Type is in Core; the facade and Build are Public
subsystemOf :: Text -> Maybe Text
subsystemOf name
    | name `elem` ["Language.Ouroboros", "Language.Ouroboros.Build"] = Just "Public"
    | otherwise = T.takeWhile (/= '.') <$> T.stripPrefix "Language.Ouroboros.Internal." name


-- Language.Ouroboros.Internal.Canon is the entry of Language.Ouroboros.Internal.Canon.Infix; the
-- facade is no entry, Build standing beside it, public as it is
isEntryOf :: Text -> Text -> Bool
isEntryOf entry child = "Language.Ouroboros.Internal." `T.isPrefixOf` entry && (entry <> ".") `T.isPrefixOf` child
