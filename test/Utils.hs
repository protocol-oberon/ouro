{-# LANGUAGE CPP       #-}
{-# LANGUAGE DataKinds #-}

module Utils where

import           Control.Monad.IO.Class                         (MonadIO, liftIO)
import qualified Data.ByteString                                as BS
import           Data.Char                                      (isSpace)
import           Data.Foldable                                  (toList)
import qualified Data.Map.Strict                                as Map
import           Data.Maybe                                     (fromJust)
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import qualified Data.Text.Lazy                                 as TL
import           Hedgehog
import           Hedgehog.Internal.Property                     (Property (..))
import           Hedgehog.Internal.Report                       (Report (..), Result (..))
import           Hedgehog.Internal.Runner                       (checkReport)
import qualified Hedgehog.Internal.Seed                         as Seed
import           Language.Ouroboros                             (CompilationResult (..), compile, compileWith,
                                                                 decodeSource, defaultOptions, toJSON)
import           Language.Ouroboros.Build                       (BuildResult (..))
import           Language.Ouroboros.Internal.Core.Error         (ErrorContext (..), OuroError (..), OuroWarning (..))
import qualified Language.Ouroboros.Internal.Core.Json          as I
import qualified Language.Ouroboros.Internal.Core.Kinds         as JLD
import           Language.Ouroboros.Internal.Diagnostic.Message (smartErrorCode, smartWarningCode, warningBlurb,
                                                                 warningSummary)
import           Language.Ouroboros.Internal.Eval.Builtins      (parseISO8601)
import           Text.Megaparsec                                (SourcePos, initialPos, sourceColumn, sourceLine,
                                                                 sourceName, unPos)
#if defined(mingw32_HOST_OS)
import           Control.Exception    (IOException, bracket_, catch)
import           System.Win32.Console (getConsoleOutputCP, setConsoleOutputCP)
#endif


-- Hedgehog writes its report as UTF-8 (✓, ━, ┃), but a Windows console decodes what it is
-- sent with its own code page, such as 850. As in ouro's own main, the console is switched
-- to UTF-8 (65001) while the tests run and restored afterwards; without a console (output
-- redirected) nothing is changed. Both test suites run under it.
withUtf8Console :: IO a -> IO a
#if defined(mingw32_HOST_OS)
withUtf8Console action = do
    previous <- getConsoleOutputCP
    case previous of
        0           -> action
        _hasConsole -> bracket_ (trySet 65001) (trySet previous) action
    where
    trySet codePage = setConsoleOutputCP codePage `catch` \(_ :: IOException) -> pure ()
#else
withUtf8Console = id
#endif


-- runCompileInline :: String -> CompilationResult
-- runCompileInline = compile "Test Suite" . T.pack


shouldCompileTo :: (MonadTest m, MonadIO m) => FilePath -> String -> FilePath -> m ()
shouldCompileTo source graph expected = do
    -- Both files are read as UTF-8, as the compiler reads its source, whatever the code page
    testContent <- readUtf8 source
    trgtContent <- TL.fromStrict <$> readUtf8 expected

    -- A source file on disk is ML, as the fixtures are
    let res = compile source graph testContent

    case res of
        CompilationSuccess _ ast -> do
            let json = toJSON defaultOptions ast
            -- Hedgehog's assertion operator provides automatic diffing
            json === trgtContent

        CompilationFailure _ err -> do
            -- 'annotate' attaches the error message to the test failure log
            annotate (show err)
            -- 'failure' explicitly fails the property
            failure

    where
    readUtf8 path = liftIO (readSourceFile path) >>= \case
        Right content -> pure content
        Left  err     -> annotate (T.unpack err) >> failure

-- A file's bytes decoded as Ouro source is, as UTF-8: the library reads no files, so its
-- tests read their own
readSourceFile :: FilePath -> IO (Either Text Text)
readSourceFile path = decodeSource path <$> BS.readFile path

fixture :: FilePath -> FilePath
fixture path = "./test/fixtures/" <> path


-- A fixed gap's old pin, run negated: it passes only while the pin fails, so the gap's old,
-- incorrect behaviour coming back fails the suite. The pin runs silently. It passes when the
-- pin fails for any reason, a setup that no longer works included, so a fixed gap always has
-- a test of the correct behaviour as well.
fixedGap :: Property -> Property
fixedGap pin = withTests 1 . property $ do
    seed   <- Seed.random
    report <- evalIO (checkReport (propertyConfig pin) 30 seed (propertyTest pin) (const (pure ())))
    case reportStatus report of
        Failed _ -> success
        _other   -> annotate "The gap's old behaviour is back: its pin passes." >> failure


-- A build's graphs and their JSON, by key, whitespace ignored: keyed by module and graph in
-- the library, by the file it is written to in the CLI
outputsAre :: (Eq k, Show k) => [(k, Text)] -> BuildResult k -> PropertyT IO ()
outputsAre expected = \case
    BuildSuccess _ outputs -> [ (key, squash (TL.toStrict (toJSON defaultOptions ast))) | (key, ast) <- outputs ] === [ (key, squash json) | (key, json) <- expected ]
    BuildFailure _ errs    -> annotate (show errs) >> failure

squash :: Text -> Text
squash = T.filter (not . isSpace)

-- An error's text, with its blurb, unescaped: show would double a Windows path's backslashes
errorText :: OuroError -> Text
errorText (OuroError _ context) = contextText context
    where
    contextText = \case
        AnnotatedContext blurb inner -> blurb <> "\n" <> contextText inner
        other                        -> T.pack (show other)


-- A record without a context, of the given attribute pairs: {"k1": v1, "k2": v2}
mkObj :: [(String, I.Expr 'JLD.Primitive)] -> I.Expr 'JLD.Primitive
mkObj pairs = I.Record [ (T.pack k, val) | (k, val) <- pairs ]

mkArr :: [I.Expr 'JLD.Primitive] -> I.Expr 'JLD.Primitive
mkArr = I.Array

mkDate :: String -> I.Expr JLD.Primitive
mkDate s = I.Date (fromJust $ parseISO8601 s)

nullPos :: SourcePos
nullPos = initialPos "test-suite"


-- Inline programs: compile the graph g from source text. A program imports the bundled modules
-- and any held in memory.
compileG :: Text -> CompilationResult
compileG = compile "inline-test" "g"

compileWithModules :: [(Text, Text)] -> Text -> CompilationResult
compileWithModules modules = compileWith (Map.fromList modules) "inline-test" "g"

#include "Compiling.inc"
