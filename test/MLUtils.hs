{-# LANGUAGE CPP #-}

-- The test helpers for programs written in ML Ouro: Utils's, each compiling ML. A program
-- imports the bundled modules and any held in memory, which are read as ML too.
module MLUtils where

import           Data.Foldable                (toList)
import           Data.Functor.Identity        (runIdentity)
import qualified Data.Map.Strict              as Map
import           Data.Ouro                    (CompilationResult (..), compile, compileUsing,
                                               defaultOptions, toJSON)
import           Data.Ouro.Error.Diagnostics  (smartErrorCode, smartWarningCode,
                                               warningBlurb, warningSummary)
import           Data.Ouro.Error.Types        (OuroError (..), OuroWarning (..))
import           Data.Ouro.Lisp.Module.Loader (LoadEnv (..), fromSources, readModuleSource)
import           Data.Text                    (Text)
import qualified Data.Text                    as T
import qualified Data.Text.Lazy               as TL
import           Hedgehog
import           Text.Megaparsec              (sourceColumn, sourceLine, sourceName, unPos)
import           Utils                        (squash)


-- Inline programs: compile the graph g from ML source text
compileG :: Text -> CompilationResult
compileG = compile "inline-test" "g"

-- An ML program importing modules held in memory, each read as ML
compileWithModules :: [(Text, Text)] -> Text -> CompilationResult
compileWithModules modules = runIdentity . compileUsing loader "inline-test" "g"
    where
    loader = (fromSources (Map.fromList modules)) { readHostSource = readModuleSource }

#include "Compiling.inc"
