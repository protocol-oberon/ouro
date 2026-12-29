{-|
Description : A module's source cut into its top-level items, before any is parsed
Stability   : internal
-}
-- The pre-parse: a module's source cut into its items, each import, export and infix line and
-- each declaration, before any is parsed. An item begins at a line whose first character, at
-- column 1, is code, and runs to the end of its last line of code. What lies between two items,
-- a comment or a blank line, is the module's gap, in no item, so an edit there changes none of
-- them. A line within a comment, which nests, a text, or a prose's lines is no line of its own,
-- so the split reads those three as the parser does, and nothing else.
module Language.Ouroboros.Internal.Syntax.Split
( Item (..)
, Kind (..)
, split
, itemText
, gaps
) where

import           Data.Char          (isAlphaNum, isSpace)
import           Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import           Data.Maybe         (isJust)
import           Data.Text          (Text)
import qualified Data.Text          as T


-- An item of a module: what it is, and where it stands in its file
data Item = Item
    { itemKind   :: !Kind  -- what its first word says it is
    , itemOffset :: !Int   -- its first character's offset in the file
    , itemLength :: !Int   -- its characters, to the end of its last line of code
    }
    deriving (Show, Eq)

-- What an item is, by its first word
data Kind
    = Import        -- import std/text
    | Export        -- export name, one a line
    | Infix         -- infix left (<+>) above (+)
    | Declaration   -- let or refinement, or whatever else stands at column 1, the parser's to refuse
    deriving (Show, Eq)

-- How a character is read, carried from one line to the next
data Mode
    = Code          -- code, where a comment, a text or a prose may open
    | Comment !Int  -- a comment, nested this deep
    | InText        -- a text, closed by its quote
    | Prose   !Int  -- a prose's text, to its line's end, its bars in this column
    deriving (Eq)

-- A line as the split reads it
data Line = Line
    { lineStart   :: !Int          -- its first character's offset
    , lineEnd     :: !Int          -- its end's offset, before its line break
    , lineBegins  :: !Bool         -- whether an item begins on it
    , lineCode    :: !(Maybe Int)  -- the offset after its last character of code, if it has one
    , lineEndMode :: !Mode         -- how the next line's first character is read
    }


-- A module's items, in the order written
split :: Text -> [Item]
split source = map item (regions (readLines source))
    where
    item region@(first :| _) = Item (kindOf (T.drop start source)) start (lineEnd (lastLine region) - start)
        where
        start = lineStart first

-- An item's last line: its last line of code, or past it the line a comment open at that line's
-- end closes on, so a comment begun after its code is the item's whole. Its first line is code.
lastLine :: NonEmpty Line -> Line
lastLine region = case drop lastCode lines' of
    l : rest -> through (l :| rest)
    []       -> NE.head region
    where
    lines'   = NE.toList region
    lastCode = maximum (0 : [ i | (i, l) <- zip [0 ..] lines', isJust (lineCode l) ])

    -- On while a comment is open at a line's end and a line follows
    through (l :| rest) = case (lineEndMode l, rest) of
        (Comment _, r : rs) -> through (r :| rs)
        _closed             -> l

-- An item's text in its file
itemText :: Text -> Item -> Text
itemText source (Item _ offset len) = T.take len (T.drop offset source)

-- What lies between a module's items, and before the first and after the last: each gap's
-- offset and length, none empty
gaps :: Text -> [Item] -> [(Int, Int)]
gaps source items = filter ((> 0) . snd) (zipWith gap ends starts)
    where
    ends   = 0 : map (\i -> itemOffset i + itemLength i) items
    starts = map itemOffset items <> [T.length source]
    gap end start = (end, start - end)

-- The lines of a module, each from the first that begins an item to the next: what comes before
-- the first item is the module's gap
regions :: [Line] -> [NonEmpty Line]
regions = go . dropWhile (not . lineBegins)
    where
    go = \case
        l : ls -> let (body, rest) = break lineBegins ls in (l :| body) : go rest
        []     -> []

-- What an item is, by the word it begins with
kindOf :: Text -> Kind
kindOf text = case T.takeWhile identChar text of
    "import" -> Import
    "export" -> Export
    "infix"  -> Infix
    _other   -> Declaration


-- Reading the lines

-- A module's lines, each read in the mode the line before left
readLines :: Text -> [Line]
readLines source = go Code 0 (T.splitOn "\n" source)
    where
    go mode offset = \case
        text : rest -> let l = readLine mode offset text in l : go (lineEndMode l) (offset + T.length text + 1) rest
        []          -> []

-- A line, read from the mode the one before it left. A prose goes on to a line whose bar stands
-- in its first's column, and no further, so such a line is the prose's and no other is
readLine :: Mode -> Int -> Text -> Line
readLine before offset text = Line offset (offset + T.length text) begins code after
    where
    mode            = continued before text
    begins          = mode == Code && startsCode text
    (after, code)   = scan mode (T.unpack text) offset 1 Nothing

-- The mode a line begins in: a prose's only while its bar stands in the prose's column
continued :: Mode -> Text -> Mode
continued mode text = case mode of
    Prose column
        | (indent, rest) <- T.span (== ' ') text
        , T.length indent + 1 == column
        , Just ('|', _) <- T.uncons rest
            -> mode
    Prose _
        -> Code
    other
        -> other

-- Whether a line's first character, at column 1, is code: not space, and opening no comment
startsCode :: Text -> Bool
startsCode text = case T.uncons text of
    Just (c, _) -> not (isSpace c) && not ("(*" `T.isPrefixOf` text)
    Nothing     -> False

-- A line's characters read one by one: the mode its end leaves, and the offset after its last
-- character of code. Space is no code, nor is a comment; a text and a prose are, all of them.
scan :: Mode -> String -> Int -> Int -> Maybe Int -> (Mode, Maybe Int)
scan mode chars offset column code = case (mode, chars) of
    (_,         [])                -> (mode, code)
    (Code,      '(' : '*' : rest)  -> scan (Comment 1) rest (offset + 2) (column + 2) code
    (Code,      '"' : rest)        -> scan InText rest (offset + 1) (column + 1) (Just (offset + 1))

    -- A word whole, so prose is read only where it is the keyword, not part of a name
    (Code,      cs@(c : _))
        | identChar c
            -> let (word, rest) = span identChar cs
                   n            = length word
               in case word of
                      "prose" -> afterProse rest (offset + n) (column + n) (Just (offset + n))
                      _other  -> scan Code rest (offset + n) (column + n) (Just (offset + n))
    (Code,      c : rest)
        | isSpace c
            -> scan Code rest (offset + 1) (next column c) code
    (Code,      _ : rest)          -> scan Code rest (offset + 1) (column + 1) (Just (offset + 1))
    (Comment n, '(' : '*' : rest)  -> scan (Comment (n + 1)) rest (offset + 2) (column + 2) code
    (Comment 1, '*' : ')' : rest)  -> scan Code rest (offset + 2) (column + 2) code
    (Comment n, '*' : ')' : rest)  -> scan (Comment (n - 1)) rest (offset + 2) (column + 2) code
    (Comment n, c : rest)          -> scan (Comment n) rest (offset + 1) (next column c) code
    (InText,    '\\' : _ : rest)   -> scan InText rest (offset + 2) (column + 2) (Just (offset + 2))
    (InText,    '"' : rest)        -> scan Code rest (offset + 1) (column + 1) (Just (offset + 1))
    (InText,    c : rest)          -> scan InText rest (offset + 1) (next column c) (Just (offset + 1))
    (Prose p,   c : rest)          -> scan (Prose p) rest (offset + 1) (next column c) (textual c)
    where
    textual c = case isSpace c of
        True  -> code
        False -> Just (offset + 1)

    -- After the word prose, its bar on the line: the rest of the line the prose's text
    afterProse rest offset' column' code' =
        let (indent, beyond) = span (== ' ') rest
            bar              = column' + length indent
        in case beyond of
               '|' : more -> scan (Prose bar) more (offset' + length indent + 1) (bar + 1)
                                  (Just (offset' + length indent + 1))
               _other     -> scan Code rest offset' column' code'

-- The column after a character: a tab moves to the next multiple of 8, as the parser counts
next :: Int -> Char -> Int
next column = \case
    '\t' -> ((column - 1) `div` 8 + 1) * 8 + 1
    _    -> column + 1

-- A character of a name, as the parser reads one
identChar :: Char -> Bool
identChar c = isAlphaNum c || c == '_'
