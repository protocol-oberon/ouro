{-|
Description : Where a node of the typed tree was read from, relative to its declaration
Stability   : internal
-}
-- A node's place: its offset from its declaration's first character, and its length. An edit
-- elsewhere in a module moves a declaration and nothing within it, so the spans within it stay as
-- they were. A declaration is named by its 'DeclKey', which no edit around it changes: a pass holds
-- the key of the declaration it is in, and a value made there, a closure, keeps it. A place is made
-- a line and a column only where a diagnostic is printed or a phase reads @S.Expr@, by the
-- declaration's 'Placement', where it stands in its file now, and the file's 'LineIndex'.
module Language.Ouroboros.Internal.Core.Term.Span
( Span (..)
, DeclId (..)
, DeclKey (..)
, Placement (..)
, Origin (..)
, LineIndex
, lineIndex
, absolute
) where

import qualified Data.IntMap.Strict as IntMap
import           Data.IntMap.Strict (IntMap)
import           Data.Maybe         (fromMaybe)
import           Data.Text          (Text)
import qualified Data.Text          as T
import           Text.Megaparsec    (SourcePos (..), mkPos)


-- What a node was read from: where it begins, counted in characters from its declaration's first,
-- and how many it spans
data Span = Span
    { spanOffset :: !Int   -- characters from the declaration's first to its own
    , spanLength :: !Int   -- its characters, to the end of its last token
    }
    deriving (Show, Eq)

-- A declaration, told apart from every other of its module
data DeclId
    = Defined  Text     -- let f or refinement T, by its name, unique in its module
    | Imported Text     -- import p, by the module it names
    | Exported          -- the module's export
    | Fixity   [Text]   -- infix …, by the operators it orders
    deriving (Show, Eq, Ord)

-- A declaration, the same however the file around it is edited: its module, and which it is there
data DeclKey = DeclKey
    { keyModule :: !Text     -- its module's path, linked_art/time
    , keyDecl   :: !DeclId   -- the declaration
    }
    deriving (Show, Eq, Ord)

-- Where a declaration stands in its file now, read only to make a place a line and a column: all
-- 'absolute' and lowering need, which knows no declaration's name
data Placement = Placement
    { placeFile   :: !FilePath    -- the file it was read from
    , placeOffset :: !Int         -- its first character's offset in the file
    , placeLines  :: !LineIndex   -- the file's lines
    }
    deriving (Show, Eq)

-- A declaration, and where it stands in its file now
data Origin = Origin
    { originKey   :: !DeclKey     -- the declaration
    , originPlace :: !Placement   -- where it stands
    }
    deriving (Show, Eq)

-- A file's text, and where each of its lines begins, built once for the file
data LineIndex = LineIndex
    { indexText   :: !Text           -- the file's text
    , indexStarts :: !(IntMap Int)   -- each line's first offset, to its number, 1 the first
    }
    deriving (Show, Eq)


-- The lines of a file's text
lineIndex :: Text -> LineIndex
lineIndex text = LineIndex text (IntMap.fromList (zip starts [1 ..]))
    where
    starts = 0 : [ i + 1 | (i, c) <- zip [0 ..] (T.unpack text), c == '\n' ]

-- An offset in a declaration made a place in its file: its line, and its column as the parser
-- counts it, a tab moving to the column after the next multiple of 8
absolute :: Placement -> Int -> SourcePos
absolute placement offset =
    SourcePos (placeFile placement) (mkPos line) (mkPos (T.foldl' advance 1 before))
    where
    at                   = placeOffset placement + offset
    LineIndex text index = placeLines placement
    (start, line)        = fromMaybe (0, 1) (IntMap.lookupLE at index)
    before               = T.take (at - start) (T.drop start text)

    advance column = \case
        '\t'   -> column + 8 - ((column - 1) `rem` 8)
        _other -> column + 1
