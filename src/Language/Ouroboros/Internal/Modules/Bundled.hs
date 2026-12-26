{-# LANGUAGE TemplateHaskell #-}

{-|
Description : The modules that ship inside the compiler, embedded from lib/
Stability   : internal
-}
-- The modules that ship inside the compiler. Their sources are the files in lib/, embedded
-- when the compiler is built, so (import std/base) needs no file on disk and no install path,
-- and resolving a bundled module is pure.
module Language.Ouroboros.Internal.Modules.Bundled
( bundled
, bundledFile
, bundledPaths
) where

import           Data.ByteString                          (ByteString)
import           Data.FileEmbed                           (embedDir)
import qualified Data.Map.Strict                          as Map
import           Data.Text                                (Text)
import qualified Data.Text                                as T
import qualified Data.Text.Encoding                       as TE
import           Language.Ouroboros.Internal.Modules.Prim (primModules)


-- Each bundled module's file name, for positions, and its source, by its name:
-- lib/std/base.ouro is std/base. Module paths are written with '/' on every platform, but
-- file-embed joins a folder's files with the platform's separator, '\' on Windows, so the
-- names are turned back into '/' here. A file is named as ML writes a module, snake_case,
-- lib/linked_art/base.ouro, and the module as the compiler spells it inside, linked-art/base,
-- until names are kept as ML writes them.
bundled :: Map.Map Text (FilePath, Text)
bundled = Map.fromList
    [ (T.replace "_" "-" name, ("lib/" <> T.unpack slashed, TE.decodeUtf8 bytes))
    | (path, bytes) <- files
    , let slashed = T.replace "\\" "/" (T.pack path)
    , Just name     <- [T.stripSuffix ".ouro" slashed]
    ]
    where
    files :: [(FilePath, ByteString)]
    files = $(embedDir "lib")


-- A bundled module's source by its file name, lib/std/base.ouro, so that an error inside it can be
-- shown with its line: the file is in the compiler, not on disk
bundledFile :: FilePath -> Maybe Text
bundledFile file = lookup file (Map.elems bundled)


-- Every bundled module's path, the files' and the primitive modules', which have none, for
-- the messages that list what can be imported
bundledPaths :: [Text]
bundledPaths = Map.keys bundled <> Map.keys primModules
