{-|
Description : Where a node of the typed tree was read from, relative to its declaration
Stability   : internal
-}
-- A node's place, counted from its declaration's first line. Every declaration begins at column 1,
-- so an edit elsewhere in a module moves a declaration's lines and never its columns, and the spans
-- within it stay as they were. A declaration is named by its 'DeclKey', which no edit around it
-- changes: a pass holds the key of the declaration it is in, and a value made there, a closure, keeps
-- it. A place is made absolute only where a diagnostic is printed or a phase reads @S.Expr@, by the
-- declaration's 'Origin', where it stands in its file now.
module Language.Ouroboros.Internal.Core.Term.Span
( SourceCoordinate (..)
, Span (..)
, DeclId (..)
, DeclKey (..)
, Origin (..)
, absolute
) where

import           Data.Text       (Text)
import           Text.Megaparsec (SourcePos (..), mkPos)


-- A place in a declaration: the lines below its first, and the column as the file has it
data SourceCoordinate = SourceCoordinate
    { sLine   :: !Int   -- lines below the declaration's first line, 0 on it
    , sColumn :: !Int   -- its column, 1 the first, the file's own
    }
    deriving (Show, Eq, Ord)

-- What a node was read from: its first character, and the place after its last
data Span = Span
    { spanStart :: !SourceCoordinate   -- where it begins
    , spanEnd   :: !SourceCoordinate   -- the place after its last character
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

-- Where a declaration stands in its file now, read only to make a place absolute
data Origin = Origin
    { originKey  :: !DeclKey    -- the declaration
    , originFile :: !FilePath   -- the file it was read from
    , originLine :: !Int        -- its first line in the file, 1 the first
    }
    deriving (Show, Eq)


-- A place in a declaration made a place in its file
absolute :: Origin -> SourceCoordinate -> SourcePos
absolute origin (SourceCoordinate line column) =
    SourcePos (originFile origin) (mkPos (originLine origin + line)) (mkPos column)
