{-# LANGUAGE CPP       #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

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
import           Language.Ouroboros.Internal.Canon              (canonicalModule)
import           Language.Ouroboros.Internal.Core.Error         (ErrorContext (..), OuroError (..), OuroWarning (..))
import qualified Language.Ouroboros.Internal.Core.Json          as I
import qualified Language.Ouroboros.Internal.Core.Kinds         as JLD
import           Language.Ouroboros.Internal.Core.Module        (FunctionKind (..), HigherExpression (..), Module (..),
                                                                 SomeFunction (..))
import           Language.Ouroboros.Internal.Diagnostic.Message (smartErrorCode, smartWarningCode, warningBlurb,
                                                                 warningSummary)
import           Language.Ouroboros.Internal.Eval.Builtins      (parseISO8601)
import           Language.Ouroboros.Internal.Syntax.Fixity      (builtinFixities, coherent, groupModule)
import           Language.Ouroboros.Internal.Syntax.Format      (printDecl)
import qualified Language.Ouroboros.Internal.Syntax.Parser      as ML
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


-- ML programs compiled, read and printed, as the language's suites check them
-- An ML program as the printer writes it back, its declarations in the order written
printed :: Text -> Either OuroError Text
printed source = do
    decls <- ML.parseText "p.ouro" source
    pure (T.concat (map (printDecl (refinementsOf decls)) decls))
    where
    refinementsOf :: [ML.ParsedDecl] -> [Text]
    refinementsOf decls = concatMap refinementOf decls

    refinementOf :: ML.ParsedDecl -> [Text]
    refinementOf = \case
        ML.PFunction (SomeFunction (Function RefinementKind _ name _ _ _ _)) -> [name]
        _other                                                              -> []

-- The printer writes the program with the given text in it
printsWith :: Text -> Text -> Property
printsWith source fragment = withTests 1 . property $
    case printed source of
        Right written -> annotate (T.unpack written) >> assert (fragment `T.isInfixOf` written)
        Left err      -> annotateShow err >> failure

mlFailsToParse :: Text -> Property
mlFailsToParse source = withTests 1 . property $
    case compile "gap.ouro" "out" source of
        CompilationFailure _ errs -> annotateShow errs >> assert (any (T.isInfixOf "Syntax" . T.pack . show) errs)
        CompilationSuccess _ ast  -> annotateShow ast >> failure

-- An ML program compiled for its document out, and its JSON; or its errors, or warnings, mentioning each text
mlCompiles :: Text -> Text -> Property
mlCompiles source expected = withTests 1 . property $
    case compile "closed.ouro" "out" source of
        CompilationSuccess _ ast  -> squash (TL.toStrict (toJSON defaultOptions ast)) === squash expected
        CompilationFailure _ errs -> annotateShow errs >> failure

mlFails :: Text -> [Text] -> Property
mlFails source messages = withTests 1 . property $
    case compile "closed.ouro" "out" source of
        CompilationFailure _ errs -> do
                                     annotateShow errs
                                     assert (all (\m -> any (T.isInfixOf m . T.pack . show) errs) messages)
        CompilationSuccess _ ast  -> annotateShow ast >> failure

-- Fails, and no error mentions the text
mlFailsWithout :: Text -> Text -> Property
mlFailsWithout source message = withTests 1 . property $
    case compile "closed.ouro" "out" source of
        CompilationFailure _ errs -> do
                                     annotateShow errs
                                     assert (not (any (T.isInfixOf message . T.pack . show) errs))
        CompilationSuccess _ ast  -> annotateShow ast >> failure

mlWarns, mlWarnsWithout :: Text -> Text -> Property
mlWarns source message = mlWarning source (any (T.isInfixOf message . T.pack . show))
mlWarnsWithout source message = mlWarning source (not . any (T.isInfixOf message . T.pack . show))

mlWarning :: Text -> ([OuroWarning] -> Bool) -> Property
mlWarning source holds = withTests 1 . property $
    case compile "closed.ouro" "out" source of
        CompilationSuccess warnings _ -> annotateShow warnings >> assert (holds warnings)
        CompilationFailure _ errs     -> annotateShow errs >> failure

-- An ML program refused at a place, with a message saying what is wrong
refusedWith :: Text -> Text -> Text -> Property
refusedWith place message source = withTests 1 . property $
    case readML "layout.ouro" source of
        Left err -> do
                    annotateShow err
                    assert (place `T.isInfixOf` T.pack (show err) && message `T.isInfixOf` T.pack (show err))
        Right _  -> annotate "parsed" >> failure

-- Two ML programs, read and made canonical, the same tree without positions
sameML :: Text -> Text -> Property
sameML one other = withTests 1 . property $
    case (canonicalModule <$> readML "one.ouro" one, canonicalModule <$> readML "other.ouro" other) of
        (Right a, Right b) -> erased a === erased b
        (Left err, _)      -> annotate ("first: " <> show err) >> failure
        (_, Left err)      -> annotate ("second: " <> show err) >> failure

-- An ML module read as the compiler reads one: parsed, then its operator chains grouped by the
-- order in scope, here the built-ins', these programs importing no operator
readML :: FilePath -> Text -> Either OuroError Module
readML file source = do
    parsed <- ML.parseModule file source
    coherent builtinFixities parsed
    groupModule builtinFixities parsed

-- A module shown with its positions set aside
erased :: Module -> Text
erased = strip . T.pack . show
    where
    strip t = case T.breakOn "SourcePos {" t of
        (before, rest) | T.null rest -> before
                       | otherwise   -> before <> "@" <> strip (T.drop 1 (T.dropWhile (/= '}') rest))

ml :: [Text] -> Text
ml = T.unlines
