{-# LANGUAGE GADTs #-}
-- The pre-parse: a module's source cut into its top-level items before any is parsed. Its own
-- reading of comments, texts and prose agrees with the parser's, so every module of lib/ and every
-- fixture splits where the parser puts its declarations, and its items and gaps joined again are
-- its source.
module Ouro.SplitTest
( splitting
) where

import           Control.Monad                              (filterM, forM)
import qualified Data.ByteString                            as BS
import           Data.List                                  (sort)
import           Data.Maybe                                 (mapMaybe)
import           Data.Text                                  (Text)
import qualified Data.Text                                  as T
import           Data.Text.Encoding                         (decodeUtf8)
import           Hedgehog
import           Language.Ouroboros.Internal.Core.Module    (HigherExpression (..), Import (importPos), SomeFunction (..),
                                                             Fixity (..))
import           Language.Ouroboros.Internal.Syntax.Parser  (ParsedDecl (..), Written (..), headerItems, parseText)
import           Language.Ouroboros.Internal.Syntax.Split
import           System.Directory                           (doesDirectoryExist, listDirectory)
import           System.FilePath                            (takeExtension, (</>))
import           Text.Megaparsec                            (SourcePos (..), unPos)


splitting :: Group
splitting = Group "The pre-parse: a module's items and its gaps"
    [ ("each declaration an item",                 itemsAre "let a = 1\nlet b = 2\n" [(Declaration, "let a = 1"), (Declaration, "let b = 2")])
    , ("an item's kind by its first word",         kindsAre "import std/text\nexport a\ninfix left (<+>) above (+)\nlet a = 1\n"
                                                            [Import, Export, Infix, Declaration])
    , ("an item runs over its lines below it",     itemsAre "let a =\n  b = 1\n  c = 2\nlet d = 3\n"
                                                            [(Declaration, "let a =\n  b = 1\n  c = 2"), (Declaration, "let d = 3")])
    , ("a comment at column 1 between is a gap",   itemsAre "let a = 1\n(* a note *)\nlet b = 2\n" [(Declaration, "let a = 1"), (Declaration, "let b = 2")])
    , ("and so are blank lines",                   gapsAre "let a = 1\n\n\nlet b = 2\n" ["\n\n\n", "\n"])
    , ("a comment on an item's line is its own",   itemsAre "let a = 1  (* one *)\nlet b = 2\n" [(Declaration, "let a = 1  (* one *)"), (Declaration, "let b = 2")])
    , ("and one begun there, whole",               itemsAre "let a = 1 (* one\n  and more *)\nlet b = 2\n"
                                                            [(Declaration, "let a = 1 (* one\n  and more *)"), (Declaration, "let b = 2")])
    , ("a comment at column 1 inside is its own",  itemsAre "let a =\n(* the parts *)\n  b = 1\nlet c = 2\n"
                                                            [(Declaration, "let a =\n(* the parts *)\n  b = 1"), (Declaration, "let c = 2")])
    , ("a line within a comment begins nothing",   countIs "(* let x = 1\nlet y = 2\n(* nested *) let z = 3 *)\nlet a = 1\n" 1)
    , ("nor a line within a text",                 countIs "let a = \"one\nlet b = 2\"\nlet c = 3\n" 2)
    , ("an escaped quote ends no text",            countIs "let a = \"a \\\" quote\nlet b\"\nlet c = 3\n" 2)
    , ("a prose's text opens no comment or text",  itemsAre "let a = prose | a (* and a \" here\n              | and on\nlet b = 2\n"
                                                            [(Declaration, "let a = prose | a (* and a \" here\n              | and on"), (Declaration, "let b = 2")])
    , ("a prose ends where its bar leaves",        countIs "let a = prose | one\n  b\nlet c = 2\n" 2)
    , ("a name holding prose is no prose",         countIs "let proses = 1 | (*\nlet b = 2 *)\nlet c = 3\n" 2)
    , ("a module's items and gaps are its source", rejoins "(* a module *)\n\nimport std/text\n\nlet a = 1 (* one *)\n\n(* last *)\n")
    , ("every module, items and gaps its source",  everyModule rejoinsFile)
    , ("every module, its items the parser's",     everyModule agreesWithParser)
    , ("every module, its sets read item by item", everyModule agreesOnHeaders)
    ]


-- What the split gives

itemsAre :: Text -> [(Kind, Text)] -> Property
itemsAre source expected = withTests 1 . property $
    [ (itemKind i, itemText source i) | i <- split source ] === expected

kindsAre :: Text -> [Kind] -> Property
kindsAre source expected = withTests 1 . property $ map itemKind (split source) === expected

countIs :: Text -> Int -> Property
countIs source n = withTests 1 . property $ do
    annotateShow [ itemText source i | i <- split source ]
    length (split source) === n

gapsAre :: Text -> [Text] -> Property
gapsAre source expected = withTests 1 . property $
    [ T.take len (T.drop offset source) | (offset, len) <- gaps source (split source) ] === expected

rejoins :: Text -> Property
rejoins source = withTests 1 . property $ joined source === source

-- A module's items and gaps, in the order they stand, joined again
joined :: Text -> Text
joined source = T.concat (map snd (sort (pieces <> holes)))
    where
    items  = split source
    pieces = [ (itemOffset i, itemText source i) | i <- items ]
    holes  = [ (offset, T.take len (T.drop offset source)) | (offset, len) <- gaps source items ]


-- Every module of lib/ and every fixture

everyModule :: (FilePath -> Text -> PropertyT IO ()) -> Property
everyModule holds = withTests 1 . property $ do
    files <- evalIO (concat <$> mapM modulesIn ["lib", "test/fixtures/ouro"])
    annotate (show (length files) <> " modules")
    assert (not (null files))
    mapM_ (\file -> evalIO (decodeUtf8 <$> BS.readFile file) >>= holds file) files

-- The modules under a folder, at every depth
modulesIn :: FilePath -> IO [FilePath]
modulesIn dir = do
    entries <- map (dir </>) <$> listDirectory dir
    folders <- filterM doesDirectoryExist entries
    deeper  <- concat <$> forM folders modulesIn
    pure (sort (filter ((== ".ouro") . takeExtension) entries) <> deeper)

rejoinsFile :: FilePath -> Text -> PropertyT IO ()
rejoinsFile file source = do
    annotate file
    joined source === source

-- The split's items begin on the lines the parser's declarations begin on, one for one
agreesWithParser :: FilePath -> Text -> PropertyT IO ()
agreesWithParser file source = do
    annotate file
    declared <- evalEither (parseText file source)
    let lineOf offset = 1 + T.count "\n" (T.take offset source)
    map (lineOf . itemOffset) (split source) === sort (map declLine declared)

-- The line a parsed declaration begins on
declLine :: ParsedDecl -> Int
declLine = unPos . sourceLine . \case
    PFunction (SomeFunction (Function _ pos _ _ _ _ _)) -> pos
    PGraph (Graph pos _ _)                              -> pos
    PImport i                                           -> importPos i
    PExport pos _                                       -> pos
    PInfix f                                            -> fixityPos f

-- A module's import, export and infix lines read one item at a time, through the split, are the
-- same as the whole parse's: each kind its own set, position for position, wherever either reads
-- them from
agreesOnHeaders :: FilePath -> Text -> PropertyT IO ()
agreesOnHeaders file source = do
    annotate file
    whole <- evalEither (parseText file source)
    fromSplit <- evalEither (headerItems file source (split source))
    headerSets (mapMaybe (fromWritten . snd) fromSplit) === headerSets whole
    where
    fromWritten = \case
        WrittenDecl decl -> Just decl
        _notAHeader      -> Nothing

-- A module's declarations, sorted into its three header sets: everything else, a function or a
-- document, is none of the three and left out
headerSets :: [ParsedDecl] -> ([Import], [(SourcePos, [(Text, SourcePos)])], [Fixity])
headerSets = foldr pick ([], [], [])
    where
    pick decl (is, es, fs) = case decl of
        PImport i   -> (i : is, es, fs)
        PExport p n -> (is, (p, n) : es, fs)
        PInfix  f   -> (is, es, f : fs)
        _notAHeader -> (is, es, fs)
