-- The parser that writes Term against the parser it replaces: every module of lib/ and every
-- fixture read by both gives the same module, positions and all. Term's spans are made places
-- again as each declaration is lowered, so a span's start is tested with the tree. It goes with
-- S.Expr and the old parser.
module Ouro.ParserTermTest
( tests
) where

import           Control.Monad                             (forM)
import           Data.List                                 (sort)
import qualified Data.Text.IO                              as TIO
import           Hedgehog
import           Hedgehog.Internal.Property                (GroupName (..), PropertyName (..))
import qualified Language.Ouroboros.Internal.Syntax.Parser as New
import qualified Ouro.OldParser                            as Old
import           System.Directory                          (doesDirectoryExist, listDirectory)
import           System.FilePath                           (takeExtension, (</>))


-- A property a source, its module read by both parsers
tests :: IO Group
tests = do
    sources <- concat <$> mapM ouroFiles ["lib", "test" </> "fixtures" </> "ouro"]
    properties <- forM sources $ \file -> do
        source <- TIO.readFile file
        pure (PropertyName file, withTests 1 . property $ New.parseModule file source === Old.parseModule file source)
    pure (Group (GroupName "The parser writing Term: every source read as the old parser reads it") properties)


-- Every .ouro under a folder, in order
ouroFiles :: FilePath -> IO [FilePath]
ouroFiles folder = do
    entries <- sort <$> listDirectory folder
    concat <$> forM entries (\entry -> do
        let path = folder </> entry
        isFolder <- doesDirectoryExist path
        case (isFolder, takeExtension path) of
            (True, _)        -> ouroFiles path
            (False, ".ouro") -> pure [path]
            _other           -> pure [])
