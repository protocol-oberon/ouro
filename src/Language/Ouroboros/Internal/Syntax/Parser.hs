{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

{-|
Description : Ouro's parser: the source, read by its layout, into the surface tree
Stability   : internal
-}
-- The parser of ML Ouro: the source read by its layout into the surface tree the Lisp's parser
-- builds, the same 'S.Expr' for each form, so Canon, the analysis and the engine read either
-- alike (the switch's rule 0). The note's "The grammar, in EBNF" is its grammar.
--
-- Layout is read by columns, as the offside rule has it: every token stands right of the item it
-- belongs to, but the item's first, and a block's items stand at the column of the first. No
-- layout tokens are made.
--
-- Names are read into the compiler's own spelling: a value's snake_case into kebab-case,
-- to_string as to-string, and a type's Big-Kebab-case into lower case, Aat-Term as aat-term. Both
-- are one to one, so an ML program is the very tree of its Lisp twin. Keys are data, kept as
-- they are written.
module Language.Ouroboros.Internal.Syntax.Parser
( parseModule
, parseText
, ParsedDecl (..)
, Written (..)
, buildModuleRegistry
, checkExports
, foldProse
, parseItem
, headerItems
) where

import           Control.Monad                                  (foldM, foldM_, guard, void, when)
import           Control.Monad.Reader                           (ReaderT, asks, local, runReaderT)
import           Control.Monad.State.Strict                     (StateT, evalStateT, get, put)
import qualified Control.Monad.Trans                            as Trans
import           Data.Char                                      (GeneralCategory (MathSymbol), chr, generalCategory,
                                                                 isAlphaNum, isDigit, isHexDigit, isLower, isUpper,
                                                                 toLower, toUpper)
import           Data.Foldable                                  (traverse_)
import           Data.List                                      (groupBy)
import           Data.List.NonEmpty                             (NonEmpty (..))
import qualified Data.Map                                       as Map
import           Data.Maybe                                     (isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set                                       as Set
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Language.Ouroboros.Internal.Base.Utils         (rankBySimilarity)
import           Language.Ouroboros.Internal.Core.Error         (OuroError (..))
import           Language.Ouroboros.Internal.Core.Module        (Associativity (..), Declaration (..), Fixity (..),
                                                                 FunctionKind (..), HigherExpression (..), Import (..),
                                                                 Module (..), SomeFunction (..), exports, fixities,
                                                                 functionRegistry, graphRegistry, imports, offeredName,
                                                                 qualifierOf, splitQualified)
import qualified Language.Ouroboros.Internal.Core.Names         as Spelling
import           Language.Ouroboros.Internal.Core.Signatures    (Signature (..), builtinSignatures)
import           Language.Ouroboros.Internal.Core.Term.Lower    (lower, lowerItem, lowerType)
import           Language.Ouroboros.Internal.Core.Term.Span     (LineIndex, Placement (..), Span (..), absolute,
                                                                 lineIndex)
import qualified Language.Ouroboros.Internal.Core.Term.Types    as Term
import qualified Language.Ouroboros.Internal.Core.Tree          as S
import qualified Language.Ouroboros.Internal.Core.Type          as R
import           Language.Ouroboros.Internal.Diagnostic.Message (lexicalError, withBlurb)
import           Language.Ouroboros.Internal.Syntax.Definitions (checkFunctionName, checkParams, duplicateFunction,
                                                                 functionBody, functionDoc, graphBody,
                                                                 isFunctionKeyword, refinementParams, refinementResult,
                                                                 removedLocalDefn)
import           Language.Ouroboros.Internal.Syntax.Fixity      (builtinFixities, groupExpr)
import qualified Language.Ouroboros.Internal.Syntax.Split       as Split
import           Lens.Micro.Platform                            ((%~), (&), (.~), (^.))
import           Numeric                                        (readHex)
import           Text.Megaparsec                                hiding (parse)
import qualified Text.Megaparsec                                as M
import           Text.Megaparsec.Char
import           Text.Megaparsec.State                          (initialState)
import qualified Text.Megaparsec.Char.Lexer                     as L


-- What one parse, whole file or one item alone, never asks local for: the file, its lines, and
-- the bias added to a span's own offset to recover a real place in the file, 0 where the whole
-- file is read in one pass, an item's own offset where it is read alone, from its own slice
data Source = Source
    { sourceFile  :: FilePath    -- the file being read
    , sourceLines :: LineIndex   -- the file's lines, to make a span a place where it is lowered
    , fileBias    :: Int         -- added to a span's own offset to recover its place in the file
    }

-- What a token must stand right of: the column of the item it belongs to, and where that item
-- began, whose first token stands at that column; and where the declaration being read stands, its
-- nodes' spans counted from its first character
--
-- declStart is local, a span's zero: getOffset itself counts from here, so it stays 0 once a
-- declaration is ever fed its own slice alone, as source's fileBias is read instead to recover a
-- real place. The two are never read one off the other.
data Offside = Offside
    { refCol      :: Pos
    , itemStart   :: Int
    , pairsAhead  :: Bool        -- whether a record's pair may follow a type on its line, ending it at
                                 -- key = ; never in a definition's header, its = the body's
    , inBrackets  :: Bool        -- whether a | separates an array's elements, so no case takes it as a
                                 -- branch: inside [ ], but not inside ( ) within them
    , declStart   :: Int         -- the offset the declaration being read begins at, local to this parse
    , source      :: Source      -- the file, its lines, and this parse's bias, fixed for the whole of it
    }

-- The parser: the layout it reads by, and beneath it the offset where the last token read ended,
-- before the space after it, a node's end. The state is outside Parsec, so a branch that backtracks
-- undoes it.
type Parser = ReaderT Offside (StateT Int (Parsec Layout Text))

-- The stack collapsed to a bare Parsec action, Offside its only input left, so parseText and
-- parseItem each hand their own env and runner to the one shape written here
runStack :: Offside -> Parser a -> Parsec Layout Text a
runStack env p = evalStateT (runReaderT p env) 0

-- A caller's own Parsec action, lifted past the reader and the state to run as part of the
-- stack: the one bridge a concrete Parsec Layout Text a crosses, inside token' and infixToken'
-- alone. Every other Parsec primitive and the parser's own helpers read straight, MonadParsec
-- already reaching through ReaderT and StateT on its own.
lift :: Parsec Layout Text a -> Parser a
lift = Trans.lift . Trans.lift


-- Where the parser stops rather than guess, each in its own words: a line out of its block, by
-- columns; two operators with no order between them; a literal applied to what follows it
data Layout
    = Misaligned         Pos Pos   -- a line between two blocks' columns, the block's column second
    | LiteralApplied               -- a literal given arguments
    | FnApplied                    -- a function written in place given arguments
    | EmptyTagUnread               -- empty beside a type that gives no kind
    | TopLevelIndented   Pos       -- a line right of column 1 that goes on no declaration
    | PairsOnOneLine               -- two items on one line with no ; between them
    | RecordNestedOnLine           -- a record after a pair's = on its line, not in ( )
    | ValueMissing                 -- a = with no value after it
    | MapletArrow                  -- a maplet written with ->
    | MapletThread                 -- a maplet written with |>, slipped for |->
    | OffsideLine        Pos Pos   -- a line left of the item it goes on, the item's column second;
                                   -- last, so where another of these is raised at the same place,
                                   -- it is shown
    deriving (Eq, Ord, Show)

instance ShowErrorComponent Layout where
    showErrorComponent = \case
        Misaligned found expected
            -> "This line is at column " <> show (unPos found) <> ", but the lines of the block above it are at column "
                   <> show (unPos expected) <> ": it belongs to none of them. Perhaps move it to column "
                   <> show (unPos expected) <> "."
        LiteralApplied
            -> "A literal is never applied, so this is no call. Perhaps separate the elements with |, [ 1 | x | 2 ], "
                   <> "or group a call with ( ), [ 1 | (x 2) ]; a run of literals alone needs neither, [ 1 2 3 ]."
        FnApplied
            -> "A function written in place is never applied: a call is a function's name and its arguments. "
                   <> "Perhaps name it, add_one 2 where add_one = fn x => x + 1, or give it its argument with |>, "
                   <> "2 |> (fn x => x + 1)."
        EmptyTagUnread
            -> "empty takes its kind from a record or array type written beside it: empty :: Record, empty :: Array. "
                   <> "A refinement as its type, whose kind the lattice says, is not read yet."
        TopLevelIndented found
            -> "This line is at column " <> show (unPos found) <> ", but a module's definitions begin at column 1, "
                   <> "and it goes on no line above it. Perhaps move it to column 1; a definition local to another "
                   <> "is written in its where."
        PairsOnOneLine
            -> "Items on one line are separated by ;, a = 1; b = 2, as a record's pairs, a record type's maplets and "
                   <> "a where's bindings are; down the page, each begins a line of its own at the first's column."
        RecordNestedOnLine
            -> "A record in a value on its line is written in ( ), x = (a = 1; b = 2), so each ; is plainly the "
                   <> "block's it is written in; or below its key, deeper."
        ValueMissing
            -> "This = has no value after it. A key's value is written on its line, a = 1, or as a record's lines "
                   <> "below it, deeper than the key."
        MapletArrow
            -> "A maplet's sign is ↦, or |-> in ASCII: Record title ↦ Text. -> is no sign in a type."
        MapletThread
            -> "A maplet's sign is ↦, or |-> in ASCII: Record title ↦ Text. |> gives a value to a function, "
                   <> "and is no sign in a type."
        OffsideLine found item
            -> "This line is at column " <> show (unPos found)
                   <> ", but it goes on the item above it, which begins at column " <> show (unPos item)
                   <> ", and a line going on an item stands right of its column. Perhaps move it right of column "
                   <> show (unPos item) <> "."


-- A definition as written, before the compiler's checks of it, where it stands in its file: a
-- let's name, parameters, written result type, the docs written in its body, and its body's
-- lines; a refinement's; or an import or an export, read
data Written
    -- let name params : T = body: where it stands, its place, name, parameters and result type,
    -- the docs written in its body, and its body's lines
    = WrittenLet        Placement SourcePos Text [WrittenParam] (Maybe (Term.TypeTerm Span)) [(Span, Text)] [BodyLine]
    -- refinement Name params = body: where it stands, its place, name, parameters, doc and body
    | WrittenRefinement Placement SourcePos Text [WrittenParam] (Maybe Text) RefinementBody
    -- an import, an export or an infix line, checked as it is read
    | WrittenDecl       ParsedDecl

-- A refinement's body: a set-builder, <x ∈ T : φ>, its subject named, or a type alone, a
-- refinement true by its signature
data RefinementBody
    = SetBuilder SourcePos Text (Term.TypeTerm Span) (Term.Term Span)   -- <x ∈ T : φ>
    | TypeAlone  (Term.TypeTerm Span)                                   -- T

-- A parameter: its name, and its type as written, if it has one
data WrittenParam
    = WrittenParam Text (Maybe (Term.TypeTerm Span))   -- x, or (x : T)


-- A declaration, checked: a function, a document, an import, an export, or an operator's order
data ParsedDecl
    = PFunction SomeFunction                    -- a procedure, a constant or a refinement
    | PGraph    (HigherExpression 'GraphExpr)   -- a document
    | PImport   Import                          -- an import
    | PExport   SourcePos [(Text, SourcePos)]   -- the export, each name at its place
    | PInfix    Fixity                          -- an infix line, its operators' order


-- A module's declarations gathered into it, each checked against those before it: a name defined
-- once, imports and exports first, two imports never one qualifier
buildModuleRegistry :: [ParsedDecl] -> Either OuroError Module
buildModuleRegistry = foldM insertDecl emptyModule
    where
    emptyModule = Module Map.empty Map.empty [] [] Set.empty []

    insertDecl :: Module -> ParsedDecl -> Either OuroError Module
    insertDecl m = \case
                    (PFunction t@(SomeFunction (Function _ pos name _ _ _ _)))
                        -> do
                           checkFunctionName name pos
                           case Map.member name (m ^. functionRegistry) of
                               True  -> Left (duplicateFunction name pos)
                               False -> Right $ m & functionRegistry %~ Map.insert name t
                    (PGraph    g@(Graph    _ name body)) -> do
                                                            validateGraphBody body
                                                            Right $ m & graphRegistry %~ Map.insert name g
                    (PImport imp)
                        -> do
                           comesFirst m (importPos imp)
                           case filter ((== qualifierOf imp) . qualifierOf) (m ^. imports) of
                               earlier : _ -> Left (qualifierClash earlier imp)
                               []          -> Right $ m & imports %~ (<> [imp])
                    (PInfix fixity)
                        -> Right $ m & fixities %~ (<> [fixity])
                    (PExport pos names)
                        -> do
                           comesFirst m pos
                           case m ^. exports of
                               []         -> Right $ m & exports .~ names
                               _secondOne -> lexicalError "A module has one export, naming every function it exports."
                                             & withBlurb "Perhaps join them into one, a name a line: export f\n       g"
                                             & OuroError pos
                                             & Left

    -- Imports and exports are the first thing in a file: they say what it depends on and offers
    comesFirst m pos =
        when (not (Map.null (m ^. functionRegistry) && Map.null (m ^. graphRegistry))) $
            lexicalError "Imports and exports come first in a file, before any definition or document."
            & withBlurb ( "Perhaps move it to the top of the file, so the file's dependencies and exports are "
                       <> "the first thing read." )
            & OuroError pos
            & Left

    qualifierClash earlier imp =
        lexicalError ( "Two imports are both qualified '" <> qualifierOf imp <> "': " <> importPath earlier
                    <> " and " <> importPath imp <> "." )
        & withBlurb ( "Each import's functions are written qualifier/name, so two imports need two qualifiers. "
                   <> "Perhaps name one with as: import " <> Spelling.valueName (importPath imp) <> " as another_name."
                    )
        & OuroError (importPos imp)

    -- Semantic validation
    validateGraphBody :: S.Expr -> Either OuroError ()
    validateGraphBody =
        \case
         S.Form pos (S.Symbol _ keyword' : _)
             | isFunctionKeyword keyword' -> Left (removedLocalDefn pos)
         S.Form _   exprs                 -> traverse_ validateGraphBody exprs
         _safeLeafs                       -> Right ()


-- Every exported name is offered once, and an unqualified one is a function of this module. A
-- qualified one is an import's, re-exported, which the static analysis checks once the imports
-- are loaded.
checkExports :: Module -> Either OuroError ()
checkExports m = foldM_ check Map.empty (m ^. exports)
    where
    defined = Map.keys (m ^. functionRegistry)

    check seen (name, pos)
        | Just earlier <- Map.lookup (offeredName name) seen
        , earlier == name
            = lexicalError ("The function '" <> name <> "' is exported twice.")
              & withBlurb "Perhaps remove one of them from the export."
              & OuroError pos
              & Left
        | Just earlier <- Map.lookup (offeredName name) seen
            = lexicalError ( "'" <> earlier <> "' and '" <> name <> "' are both exported as '" <> offeredName name
                          <> "'." )
              & withBlurb ( "A module offers one function by each name; perhaps wrap one, or import the other from "
                         <> "its own module." )
              & OuroError pos
              & Left
        | Nothing <- splitQualified name
        , not (name `elem` defined)
            = lexicalError ("The module exports '" <> name <> "', but defines no function by that name.")
              & withBlurb (exportBlurb name)
              & OuroError pos
              & Left
        | otherwise
            = Right (Map.insert (offeredName name) name seen)

    exportBlurb name =
        case rankBySimilarity name defined of
            (closest, score) : _ | score <= 3 -> "Perhaps you meant '" <> closest <> "'."
            _noneClose                        -> "A module exports its own functions only, defined in the same file."


-- prose's string, as the prose looks: the lines of each paragraph trimmed and joined with single
-- spaces, and each bare bar a paragraph break, "\n\n", wherever it is written: two in a row are
-- two breaks, and one at the start or the end is a break there.
foldProse :: [Text] -> Text
foldProse = T.concat . map piece . groupBy (\a b -> not (blank a) && not (blank b))
    where
    blank = T.null . T.strip

    -- A bare bar, alone in its group, or a paragraph's lines
    piece = \case
        [line'] | blank line' -> "\n\n"
        paragraph             -> T.unwords (map T.strip paragraph)


-- A module's source, read: its imports and exports, its definitions and its documents, as the
-- Lisp's parser gives them, checked as they are
parseModule :: FilePath -> Text -> Either OuroError Module
parseModule file source = do
    decls <- parseText file source
    built <- buildModuleRegistry decls
    checkExports built
    pure built

-- The declarations alone, each definition checked as the Lisp's parser checks its own
parseText :: FilePath -> Text -> Either OuroError [ParsedDecl]
parseText file source =
    case M.parse (runStack start topLevel) file source of
        Right written -> traverse declared written
        Left bundle   -> Left (firstError bundle)
    where
    start = Offside (mkPos 1) 0 True False 0 (Source file (lineIndex source) 0)


-- A parse error as the compiler reports one, at its place: a layout error in its own words,
-- else Megaparsec's
firstError :: ParseErrorBundle Text Layout -> OuroError
firstError bundle =
    let err :| _      = bundleErrors bundle
        (_, posState) = reachOffset (errorOffset err) (bundlePosState bundle)
        message       = case err of
                            FancyError _ fancy
                                | ErrorCustom layout : _ <- [ e | e@(ErrorCustom _) <- foldr (:) [] fancy ]
                                -> showErrorComponent layout
                            _megaparsecs
                                -> parseErrorTextPretty err
    in OuroError (pstateSourcePos posState) (lexicalError (T.strip (T.pack message)))


-- One item, parsed alone from its own place in the file, by the parser its kind reads: told the
-- truth about where it really stands, so every position it reports, here included, is the file's
-- own, with no second whole-file parse. Megaparsec is given the file's tail from the item's first
-- character, as if that were the whole of what it is reading, its own offset starting at 0 there,
-- so a token's offside checks (token', itemStart) see what they always do at a declaration's
-- first; only its line and column, seeded here, know they are not really at the file's start.
parseItem :: FilePath -> LineIndex -> Text -> Split.Item -> Parser a -> Either OuroError a
parseItem file index source item p =
    case runParser' (runStack env p) initial of
        (_, Right x)      -> Right x
        (_, Left bundle)  -> Left (firstError bundle)
    where
    env      = Offside (mkPos 1) 0 True False 0 (Source file index (Split.itemOffset item))
    tail'    = T.drop (Split.itemOffset item) source
    initial  = base { statePosState = (statePosState base) { pstateSourcePos = seeded } }
    base     = initialState file tail'
    seeded   = absolute (Placement file 0 index) (Split.itemOffset item)

-- A module's import, export and infix lines, read from wherever they stand, each by the parser
-- its kind already reads, one item at a time: no header first, each kind gathered as a set in the
-- order its items are written. Each kept beside its own Placement, not discarded once read, so a
-- cache keyed by the item has something to build on once DeclKey.keyModule reaches it.
headerItems :: FilePath -> Text -> [Split.Item] -> Either OuroError [(Placement, Written)]
headerItems file source items = traverse parseOne (mapMaybe paired items)
    where
    index = lineIndex source

    -- The parser an item's kind reads, where it is one of the module's sets; a declaration is
    -- none of these
    paired i = (,) i <$> case Split.itemKind i of
        Split.Import -> Just importDecl
        Split.Export -> Just exportDecl
        Split.Infix  -> Just infixDecl
        Split.Declaration -> Nothing

    parseOne (i, p) = (,) (Placement file (Split.itemOffset i) index) <$> parseItem file index source i p


-- A let, checked and declared: with parameters a procedure; without, a constant, or a document
-- when its written type is Document
declared :: Written -> Either OuroError ParsedDecl
declared = \case
    WrittenDecl decl
        -> Right decl

    WrittenLet placed pos name written typed docs bodyLines
        -> do
           -- Written as the definition's checks read it, once: its docs first, then its body
           let result       = lowerType placed <$> typed
               writtenLines = map (docForm placed) docs <> map (bodyLine placed) bodyLines
           params     <- traverse (parameterOf placed) written
           resultType <- traverse requirementOf result
           checkParams pos params
           -- let r : Record = empty: the definition's written type gives empty its kind; an empty
           -- given none is refused where it stands
           lines' <- traverse (typedEmpty result) writtenLines
           traverse_ untypedEmpty lines'
           case (params, result) of
               -- A constant of type Document: a document, built. Its doc goes with the
               -- definition, as the Lisp's (document …) has none.
               ([], Just (S.Symbol _ "document"))
                   -> PGraph . Graph pos name <$> graphBody name pos (filter (not . isDoc) lines')

               _definition
                   -> do
                      (doc, results) <- functionDoc name lines'
                      body <- functionBody name pos results
                      pure (PFunction (SomeFunction
                          (Function ProcedureKind pos name doc params resultType (S.Form pos [body]))))

    -- A refinement: its subject first, then its arguments, as the Lisp's define/refinement. A
    -- type alone names no subject, and is the subject's type, with no body; its subject is
    -- named %subject, which no program can write.
    WrittenRefinement placed pos name written doc writtenBody
        -> do
           arguments <- traverse (parameterOf placed) written
           (subject, results) <- case writtenBody of
               SetBuilder _ subjectName domain condition
                   -> do
                      ty <- requirementOf (lowerType placed domain)
                      pure (S.Param subjectName (Just ty) Nothing, [lower placed condition])
               TypeAlone domain
                   -> do
                      ty <- requirementOf (lowerType placed domain)
                      pure (S.Param "%subject" (Just ty) Nothing, [])
           let params = subject : arguments
           checkParams pos params
           refinementParams name pos params
           resultType <- refinementResult pos Nothing
           body <- case results of
                       []       -> pure []
                       written' -> pure <$> functionBody name pos written'
           pure (PFunction (SomeFunction (Function RefinementKind pos name doc params resultType (S.Form pos body))))
    where
    parameterOf placed (WrittenParam name ty) =
        (\t -> S.Param name t Nothing) <$> traverse (requirementOf . lowerType placed) ty

    -- A doc as the definition's checks read it, a form among its lines
    docForm placed (s, text) = S.Form pos [S.Symbol pos "doc", S.Literal pos (S.Str text)]
        where
        pos = absolute placed (spanOffset s)

    -- A line of the body: a record, an expression, or a record's line standing alone, which the
    -- checks refuse as they did
    bodyLine placed = \case
        ItemLine item -> lowerItem placed item
        LineOf   e    -> lower placed e

    typedEmpty result = \case
        S.Symbol at' mark
            | mark == emptyMark
            , Just t <- result
            -> maybe (Left (OuroError at' (lexicalError (T.pack (showErrorComponent EmptyTagUnread))))) Right
                     (emptyOf t)
        other
            -> Right other

    untypedEmpty = \case
        S.Symbol at' mark
            | mark == emptyMark
            -> Left (OuroError at' (lexicalError ( "empty takes its kind from a type written beside it. Perhaps "
                                                <> "empty :: Record, or empty :: Array, or the definition's type: "
                                                <> "let r : Record = empty." )))
        S.Form _ xs
            -> traverse_ untypedEmpty xs
        S.Asserted _ _ x
            -> untypedEmpty x
        _other
            -> Right ()

-- A type as a signature reads it
requirementOf :: S.Expr -> Either OuroError (SourcePos, R.Type)
requirementOf written = case S.readType written of
    Right ty -> Right (S.exprPos written, ty)
    Left _   -> Left (OuroError (S.exprPos written) (lexicalError "This is not a type."))

isDoc :: S.Expr -> Bool
isDoc = \case
    S.Form _ (S.Symbol _ "doc" : _) -> True
    _other                          -> False


-- Layout

sc :: MonadParsec Layout Text m => m ()
sc = L.space space1 empty (L.skipBlockCommentNested "(*" "*)")

here :: Parser SourcePos
here = getSourcePos

-- What a parser reads, with its span: from where its first token begins to where its last ended,
-- counted from its declaration's first character
spanned :: Parser a -> Parser (Span, a)
spanned p = do
    first <- asks declStart
    start <- getOffset
    x     <- p
    end   <- get
    pure (Span (start - first) (end - start), x)

-- Where the declaration being read stands in its file: its bias and its own local zero together
placement :: Parser Placement
placement = build <$> asks source <*> asks declStart
    where
    build s start = Placement (sourceFile s) (fileBias s + start) (sourceLines s)

-- A typed node written as S.Expr where the parser reads it: a value computed in a type, its
-- operators grouped there, until fixity is read on Term
lowered :: Term.Term Span -> Parser S.Expr
lowered term = (`lower` term) <$> placement

-- A node made of what a parser reads and its span
leaf :: (Span -> a -> Term.Term Span) -> Parser a -> Parser (Term.Term Span)
leaf make p = uncurry make <$> spanned p

column, line :: Parser Pos
column = sourceColumn <$> here
line   = sourceLine <$> here

-- A token: right of its item's column, or its item's first. Where it ends, before the space after
-- it, is kept as the end of the node it closes.
token' :: Parsec Layout Text a -> Parser a
token' p = do
    ref    <- asks refCol
    start  <- asks itemStart
    offset <- getOffset
    c <- column
    -- At the input's end there is no line, only what was expected, which the token's own failure says
    end <- atEnd
    when (c <= ref && offset /= start && not end) (customFailure (OffsideLine c ref))
    x <- lift p
    getOffset >>= put
    x <$ sc

-- An infix operator's token: as any token, or at its item's own column, F#'s exception, so a
-- line may begin with the operator that continues the line above, a pipeline's steps under its
-- subject. There it is followed by a space, |> f, which a key beginning with an operator's
-- character, @graph, never is; so a line beginning with an operator begins no item, and none is
-- read two ways.
infixToken' :: Parsec Layout Text a -> Parser a
infixToken' p = do
    ref    <- asks refCol
    start  <- asks itemStart
    offset <- getOffset
    c <- column
    end <- atEnd
    when (c < ref && offset /= start && not end) (customFailure (OffsideLine c ref))
    x <- lift p
    getOffset >>= put
    case c == ref && offset /= start of
        True  -> x <$ (lookAhead spaceChar *> sc)
        False -> x <$ sc

infixSym :: Text -> Parser ()
infixSym s = void (infixToken' (try (string s <* notFollowedBy (oneOf operatorChars))))

infixKeyword :: Text -> Parser ()
infixKeyword w = void (infixToken' (try (string w <* notFollowedBy (satisfy identChar))))

-- A block: items aligned at the column of the first, each item's tokens right of it
block :: Parser a -> Parser [a]
block item = do
    ref <- asks refCol
    c0  <- column
    guard (c0 > ref)
    -- Each item with the line it begins on
    let one = do
            offset <- getOffset
            begun  <- line
            (,) begun <$> local (\o -> o { refCol = c0, itemStart = offset }) item
    first <- one
    -- The column is read without consuming, so an error inside an item is never taken back
    rest  <- many (column >>= guard . (== c0) >> one)
    misaligned ref c0 (fst (last (first : rest)))
    pure (map snd (first : rest))

-- After a block: a line beginning an item, right of the item around the block but not at the
-- block's column, belongs to no block, and is an error in layout's terms. An item begun on the
-- line the last ones were written on, with no ; before it, is the ; forgotten.
misaligned :: Pos -> Pos -> Pos -> Parser ()
misaligned ref c0 lastBegun = do
    c <- column
    l <- line
    startsItem <- succeeds beginsItem
    when (c > ref && c /= c0 && startsItem) $ case l == lastBegun of
        True  -> customFailure PairsOnOneLine
        False -> customFailure (Misaligned c c0)
    where
    succeeds p = (True <$ lookAhead (try p)) <|> pure False

-- What begins an item: include, a pair's key =, or a maplet's key ↦
beginsItem :: MonadParsec Layout Text m => m ()
beginsItem = void (string "include" <* notFollowedBy (satisfy identChar))
         <|> try beginsPair
         <|> void (keyWritten *> sc *> (string "↦" <|> string "|->" <|> string "->"))

-- A pair's key =, but not ==, nor =>
beginsPair :: MonadParsec Layout Text m => m ()
beginsPair = keyWritten *> sc *> char '=' *> notFollowedBy (oneOf ("=>" :: String))

-- A key as it is written, before what follows it
keyWritten :: MonadParsec Layout Text m => m Text
keyWritten = takeWhile1P Nothing (\x -> identChar x || x == '@' || x == ':')

-- Items on one line, ; between them: the offside rule's block written flat, as Haskell's layout
-- reads a ; where a line begins
onOneLine :: Parser a -> Parser [a]
onOneLine item = (:) <$> item <*> many (sym ";" *> item)

-- After a line's items, before what closes them: an item begun with no ; before it is the ;
-- forgotten, refused where it begins
semicolonForgotten :: Parser ()
semicolonForgotten = do
    offset <- getOffset
    begins <- (True <$ lookAhead (try beginsItem)) <|> pure False
    when begins (refuseAt offset PairsOnOneLine)


-- Words and signs

operatorChars :: [Char]
operatorChars = "=:|<>+-*/!∩∪∖∈.↦"

-- A sign. One of operator's characters is never the start of a longer operator, = of ==; a
-- bracket is no operator's, so ) closes whatever follows it, a set-builder's > among them
sym :: Text -> Parser ()
sym s = void (token' (try (string s <* whole)))
    where
    whole = case T.all (`elem` operatorChars) s of
        True  -> notFollowedBy (oneOf operatorChars)
        False -> pure ()

-- A maplet's sign, k ↦ T: ↦, or |-> its ASCII spelling, read before | and |> could be, as
-- neither is followed by -
mapletSign :: Parser ()
mapletSign = sym "↦" <|> sym "|->"

-- A sign written where a maplet's goes, refused there: ->, and |> slipped for |->
mapletSlip :: Parser a
mapletSlip = do
    offset <- getOffset
    choice
        [ sym "->" *> refuseAt offset MapletArrow
        , sym "|>" *> refuseAt offset MapletThread ]

keywords :: [Text]
keywords = [ "let", "refinement", "import", "export", "include", "doc", "prose", "fn", "λ", "where", "with"
           , "and", "or", "otherwise", "in", "true", "false", "empty", "infix" ]

-- The words of the forms to come, kept so that each arrives as an addition: no value, parameter,
-- binding or binder may be named one, a key alone, being data, may. With the form each is kept
-- for, and a name to suggest in its place.
reserved :: [(Text, (Text, Text))]
reserved =
    [ ("the",       ("the T, the value a type determines (0.10.x)", "the_one"))
    , ("members",   ("the plural of the, the values a type determines (0.10.x)", "group_members"))
    , ("absurd",    ("absurd, the branch no value reaches (0.10.x)", "is_absurd"))
    , ("establish", ("establish, a goal for the model", "to_establish"))
    , ("admitted",  ("admitted, a goal's state, taken as given", "was_admitted"))
    , ("doctest",   ("doctest, a function's example, run at every build", "an_example"))
    , ("subset",    ("subset, ⊆'s word, a type within another; for arrays, array/subset", "is_subset"))
    , ("negate",    ("negate, ~'s word, a number negated", "negated"))
    , ("rec",       ("let rec and refinement rec, a procedure or a refinement on a cycle of calls", "recursive")) ]

-- A name that is a reserved word, refused where it is written, at the start of the name
reservedName :: (MonadParsec Layout Text m, MonadFail m) => Int -> Text -> m Text
reservedName start written = case (lookup written reserved, T.isPrefixOf "λ" written) of
    -- null: no value, so no name either; a name only beginning with it, null_result, is a name
    _ | written == "null"        -> setOffset start
                                    *> fail (T.unpack ( "null is no value in Ouro: absence is structure. Leave the key "
                                                     <> "out, or state the absence as data, with its reason" ))

    (Just (form, suggestion), _) -> setOffset start
                                    *> fail (T.unpack ( "'" <> written <> "' is reserved for the form to come, " <> form
                                                     <> ": name it otherwise, " <> suggestion ))

    -- λx: λ and its parameter, written together as the math writes them, λx. e, so no name begins with λ
    (Nothing, True)              -> setOffset start
                                    *> fail (T.unpack ( "'" <> written <> "' begins with λ, which is kept for a "
                                                     <> "function written λx. e: name it otherwise" ))

    (Nothing, False)             -> pure written


-- What λ is kept for, and what to write meanwhile
lambdaKept :: Text
lambdaKept = "λ is kept for a function written as the math writes it, its body after a dot, λx. x + 1: "
          <> "write it fn x => x + 1, the word's form, meanwhile"

-- The signs of the operators to come, kept as the words are: an operator is declared once in a
-- program, so one a program defined would meet the built-in's. With the form each is kept for.
reservedSigns :: [(Text, Text)]
reservedSigns =
    [ ("⊕", "a record overridden, with")
    , ("⊔", "records joined, adjoin")
    , ("⊎", "records joined where no key is shared")
    , ("⊢", "a statement established, establish")
    , ("⊆", "a type within another, subset")
    , ("~", "a number negated, negate")
    , ("⋃", "the union of an array of types")
    , ("⋂", "the intersection of an array of types")
    , (".", "a binder's end, λx. e, ∀ x ∈ xs. φ")
    , ("∀", "every member satisfying a condition, forall")
    , ("∃", "some member satisfying a condition, exists") ]

-- The unqualified built-in refinements the design adds, in the compiler's spelling, with what each
-- is: kept as the words are, so each arrives as an addition. Those std holds, Vector, Pair, are
-- imported and qualified, and meet no module's own.
plannedTypes :: [(Text, Text)]
plannedTypes =
    [ ("union",         "the union of two types")
    , ("intersect",     "the intersection of two types")
    , ("setminus",      "the difference of two types")
    , ("unions",        "the union of an array of types")
    , ("intersections", "the intersection of an array of types")
    , ("some",          "the arrays with an element in a type")
    , ("wkt",           "a geometry written as WKT")
    , ("grapheme",      "a text of one grapheme")
    , ("code-point",    "a text of one code point")
    , ("nfc",           "a text in normal form C")
    , ("language",      "a language's tag")
    , ("shape",         "the refinements that render as SHACL shapes")
    , ("finite",        "the numbers that are not infinite, those data holds")
    , ("module",        "a module, the record of what it exports") ]

-- A refinement a module names as a built-in, or as one the design adds, refused at its name: one
-- name is one set, never another in one file, and a module's own was never asked where the
-- built-in's name stood (gap 139)
ownTypeName :: (MonadParsec Layout Text m, MonadFail m) => Int -> Text -> m Text
ownTypeName start name = case (builtin, lookup name plannedTypes) of
    (True, _)        -> setOffset start
                        *> fail (T.unpack ("'" <> shown <> "' is a built-in refinement: name the refinement otherwise"))
    (False, Just is) -> setOffset start
                        *> fail (T.unpack ( "'" <> shown <> "' is reserved for the built-in refinement to come, " <> is
                                         <> ": name the refinement otherwise" ))
    (False, Nothing) -> pure name
    where
    shown    = Spelling.typeName name
    builtin  = R.refinementNamed name /= R.RDefined name || relation || name == "document"
    relation = maybe False (isJust . signatureRelation) (Map.lookup name builtinSignatures)

-- An operator a program names as its own, defined or ordered, that is a sign kept for a form to
-- come, refused where it is written
reservedSign :: (MonadParsec Layout Text m, MonadFail m) => Int -> Text -> m Text
reservedSign start written = case lookup written reservedSigns of
    Nothing   -> pure written
    Just form -> setOffset start
                 *> fail (T.unpack ( "'" <> written <> "' is reserved for the form to come, " <> form
                                  <> ": name the operator otherwise" ))

keyword :: Text -> Parser ()
keyword w = void (token' (try (string w <* notFollowedBy (satisfy identChar))))

identChar :: Char -> Bool
identChar c = isAlphaNum c || c == '_'

-- One part of a value's name: snake_case
lowerPart :: MonadParsec Layout Text m => m Text
lowerPart = do
    c  <- satisfy isLower
    cs <- takeWhileP Nothing (\x -> identChar x || x == '\'')
    pure (T.cons c cs)

-- A value's name, maybe qualified, in the compiler's spelling: linked_art/base is linked-art/base.
-- A reserved word is refused, never read as another token.
valueName :: Parser (SourcePos, Text)
valueName = do
    pos <- here
    name <- token' $ do
        start   <- getOffset
        written <- try $ do
            parts <- lowerPart `sepBy1` try (char '/' <* lookAhead (satisfy isLower))
            let written = T.intercalate "/" parts
            guard (written `notElem` keywords)
            pure written
        reservedName start written
    pure (pos, internal name)

-- snake_case into kebab-case, part by part
internal :: Text -> Text
internal = T.map (\c -> case c of '_' -> '-'; other -> other)

-- A type's name, Big-Kebab-case, maybe qualified, in the compiler's spelling: Aat-Term is aat-term
typeName :: Parser (SourcePos, Text)
typeName = do
    pos <- here
    name <- token' $ do
        start <- getOffset
        (qualifiers, written) <- try $ do
            qualifiers <- many (try (lowerPart <* char '/'))
            c  <- satisfy isUpper
            cs <- takeWhileP Nothing (\x -> isAlphaNum x || x == '-')
            pure (qualifiers, T.cons c cs)
        -- One spelling: a part not capitalised, Aat-term, is refused, never read as Aat-Term
        case filter (not . capitalised) (T.splitOn "-" written) of
            []       -> pure (T.intercalate "/" (map internal qualifiers <> [kebab written]))
            _lowered -> setOffset start *> fail (T.unpack (lowercasePart written))
    pure (pos, name)
    where
    capitalised w = maybe False (isUpper . fst) (T.uncons w)
    lowercasePart written =
        "'" <> written <> "' is no type's name: a type's name is Big-Kebab-Case, every part capitalised, '"
        <> T.intercalate "-" (map upperFirst (T.splitOn "-" written)) <> "'"
    upperFirst w = case T.uncons w of
        Just (h, rest) -> T.cons (toUpper h) rest
        Nothing        -> w
    -- Big-Kebab-case, each part capitalised, as the compiler's lowercase kebab-case: Aat-Term is
    -- aat-term
    kebab = T.intercalate "-" . map lowerFirst . T.splitOn "-"
    lowerFirst w = case T.uncons w of
        Just (h, rest) -> T.cons (toLower h) rest
        Nothing        -> w

-- A key, data and never translated: a word, and its hyphenated parts, sitter-null, as a key is
-- never an expression, so its - never subtracts; the - of a maplet's -> begins no part
key :: Parser (SourcePos, Text)
key = do
    pos <- here
    k <- token' . try $ do
        c     <- satisfy (\x -> isLower x || x == '_' || x == '@')
        cs    <- takeWhileP Nothing (\x -> identChar x || x == ':')
        parts <- many (try (char '-' *> takeWhile1P Nothing identChar))
        pure (T.intercalate "-" (T.cons c cs : parts))
    pure (pos, k)

stringLiteral :: Parser Text
stringLiteral = token' (char '"' *> (T.pack <$> manyTill character (char '"')))
    where
    character = (char '\\' *> escaped) <|> anySingle
    -- \n, \t, \r, \" and \\, and a code point by its hex digits, \u{2028}; any other is refused,
    -- never read as the character after it
    escaped   = choice [ '\n' <$ char 'n', '\t' <$ char 't', '\r' <$ char 'r', '"' <$ char '"', '\\' <$ char '\\'
                       , codePoint ]
                <?> "an escape: \\n, \\t, \\r, \\\", \\\\ or a code point, \\u{2028}"
    codePoint = do
        _      <- string "u{"
        digits <- takeWhile1P (Just "a hex digit") isHexDigit
        _      <- char '}'
        case readHex (T.unpack digits) of
            [(n, "")] | n <= 0x10FFFF -> pure (chr n)
            _beyond                   -> fail "a code point is at most 10FFFF"

-- Digits, a fraction and an exponent, each after the first optional: 3, 3.72, 1e308, 2.5e-3
number :: Parser Double
number = token' . try $ do
    whole    <- takeWhile1P Nothing isDigit
    fraction <- optional (try (char '.' *> takeWhile1P Nothing isDigit))
    power    <- optional (try (exponentPart <* notFollowedBy (satisfy identChar)))
    notFollowedBy (satisfy identChar)
    pure (read (T.unpack whole <> maybe "" (("." <>) . T.unpack) fraction <> maybe "" T.unpack power))
    where
    -- read takes 1e5 and 1e-5, never 1e+5, so a + is dropped
    exponentPart = do
        _      <- oneOf ['e', 'E']
        sign   <- optional (oneOf ['+', '-'])
        digits <- takeWhile1P Nothing isDigit
        pure $ case sign of
            Just '-' -> "e-" <> digits
            _plus    -> "e" <> digits


-- A module

-- Each declaration at column 1. A line right of it that no declaration above took goes on none of
-- them, and is refused, never read as a declaration of its own. A token left mid-line is no line,
-- and is the end of input's error, its declaration not reading it.
topLevel :: Parser [Written]
topLevel = do
    source <- getInput
    sc *> many declaration <* indented source <* eof
    where
    declaration = do
        column >>= guard . (== pos1)
        offset <- getOffset
        -- A declaration begins its own layout, and its nodes' spans count from its first character
        local (\o -> o { refCol     = pos1
                       , itemStart  = offset
                       , pairsAhead = True
                       , inBrackets = False
                       , declStart  = offset }) top

    indented source = do
        c <- column
        end <- atEnd
        offset <- getOffset
        let beginsLine = T.all (`elem` (" \t" :: String)) (T.takeWhileEnd (/= '\n') (T.take offset source))
        when (not end && c /= pos1 && beginsLine) (customFailure (TopLevelIndented c))

top :: Parser Written
top = choice [importDecl, exportDecl, infixDecl, letDecl, refinementDecl]

-- infix left (<>) above (==) below (*): the order of a module's own operators, those named alike,
-- then the operators they are declared above and below. left, right, none, above and below are
-- words of this line alone.
infixDecl :: Parser Written
infixDecl = do
    pos <- here
    keyword "infix"
    chaining  <- choice [ LeftToRight <$ word "left", RightToLeft <$ word "right", NotChaining <$ word "none" ]
    operators <- some ownFixityOperator
    above     <- option [] (word "above" *> some fixityOperator)
    below     <- option [] (word "below" *> some fixityOperator)
    pure (WrittenDecl (PInfix (Fixity pos chaining operators above below)))
    where
    word w = void (token' (try (string w <* notFollowedBy (satisfy identChar))))

    -- An operator on an infix line: (op), or the words the built-ins' are, and, or, in
    fixityOperator = choice
        [ "and" <$ keyword "and"
        , "or"  <$ keyword "or"
        , "in"  <$ (keyword "in" <|> sym "∈")
        , snd <$> operatorRef ]

    -- The operators the line declares, its module's own, none a sign kept for a form to come
    ownFixityOperator = choice
        [ "and" <$ keyword "and"
        , "or"  <$ keyword "or"
        , "in"  <$ (keyword "in" <|> sym "∈")
        , snd <$> ownOperator ]

-- An operator named as a value, (<>), or qualified, number/(-), in the compiler's spelling. Spaces
-- may sit inside the parentheses, and must for one beginning with *, ( * ), (* opening a comment.
operatorRef :: Parser (SourcePos, Text)
operatorRef = do
    pos <- here
    name <- token' . try $ do
        qualifiers <- many (try (lowerPart <* char '/'))
        _ <- char '(' <* hspace
        op <- operatorToken
        _ <- hspace *> char ')'
        pure (T.intercalate "/" (map internal qualifiers <> [internalOperator op]))
    pure (pos, name)

-- An operator a module defines or orders as its own, (<+>), unqualified: a sign kept for a form to
-- come is refused at the sign
ownOperator :: Parser (SourcePos, Text)
ownOperator = do
    pos <- here
    name <- token' $ do
        _       <- try (char '(' <* hspace <* lookAhead (satisfy isOperatorChar))
        start   <- getOffset
        written <- operatorToken
        _       <- hspace *> char ')'
        reservedSign start written
    pure (pos, internalOperator name)

-- import linked_art/base, or under another name, import aat/currency/iso as currency_iso
importDecl :: Parser Written
importDecl = do
    pos <- here
    keyword "import"
    (_, path) <- valueName
    alias <- optional (keyword "as" *> (snd <$> valueName))
    pure (WrittenDecl (PImport (Import pos path alias)))

-- export, then the names it offers, one a line, aligned under the first: a refinement's as a type
-- is written, Root
exportDecl :: Parser Written
exportDecl = do
    pos <- here
    keyword "export"
    c0    <- column
    names <- block (operatorRef <|> typeName <|> valueName)
    -- A line after the names, right of column 1 but not at theirs, is a name out of their column
    l   <- line
    c   <- column
    end <- atEnd
    let lastLine = maybe l (sourceLine . fst) (listToMaybe (reverse names))
    when (not end && l /= lastLine && c /= pos1 && c /= c0) (customFailure (Misaligned c c0))
    pure (WrittenDecl (PExport pos [ (name, at') | (at', name) <- names ]))

-- let name params : Type = body
letDecl :: Parser Written
letDecl = do
    placed <- placement
    pos <- here
    keyword "let"
    -- a value's name, or an operator's in parentheses, let (<>) (xs : Array a) (ys : Array a)
    (_, name) <- ownOperator <|> valueName
    params    <- many parameter
    -- The result's type runs to the body's =: Array a =, a its argument and never a pair's key
    result    <- optional (sym ":" *> local (\o -> o { pairsAhead = False }) typeExpr)
    uncurry (WrittenLet placed pos name params result) <$> definitionBody

-- refinement Name params = body: its doc, if it has one, then a set-builder or a type, on the
-- line or a block below it
refinementDecl :: Parser Written
refinementDecl = do
    placed <- placement
    pos <- here
    keyword "refinement"
    start <- getOffset
    (_, name) <- typeName <?> "the refinement's name, a type's, in Big-Kebab-Case: Titled, Aat-Term"
    _ <- ownTypeName start name
    params <- many parameter
    eqLine <- line
    sym "="
    after <- line
    (doc, body) <- case after == eqLine of
        True  -> (,) Nothing <$> refinementBody
        False -> do
                 ref <- asks refCol
                 c <- column
                 guard (c > ref)
                 offset <- getOffset
                 local (\o -> o { refCol = c, itemStart = offset }) $ do
                     doc <- optional (keyword "doc" *> (stringLiteral <|> prose))
                     -- The body on the doc's column, its first token there
                     bodyOffset <- getOffset
                     body <- local (\o -> o { itemStart = bodyOffset }) refinementBody
                     pure (doc, body)
    pure (WrittenRefinement placed pos name params doc body)

-- <x ∈ T : φ>, or a type alone
refinementBody :: Parser RefinementBody
refinementBody = setBuilder <|> (TypeAlone <$> typeExpr)
    where
    setBuilder = do
        _ <- try (sym "<" <* lookAhead valueName)
        (pos, subject) <- valueName
        sym "∈" <|> keyword "in"
        domain <- typeExpr
        sym ":"
        condition <- expression
        sym ">"
        pure (SetBuilder pos subject domain condition)

-- A parameter: (name : Type), (a : Refinement) for a type given as an argument, or a name alone,
-- untyped. Once ( name : is read it is a parameter, so an error in its type is the type's
parameter :: Parser WrittenParam
parameter = choice
    [ do
          -- ( name : seen first, so a reserved name is refused as one, not read past
          try (sym "(" <* lookAhead ((key <|> typeName) *> sym ":"))
          (_, name) <- (valueName <|> typeName) <* sym ":"
          written <- typeExpr
          sym ")"
          pure (WrittenParam name (Just written))
    , (\(_, name) -> WrittenParam name Nothing) <$> valueName ]

-- '=' and what a definition gives, a block: a doc first, then a record's lines, or one
-- expression. The block begins where its first line does, on the = line or below it, F*'s layout among them,
-- the result's type on a line of its own and the body after the =, its lines under its first:
--
--   let search (sought : Text) (sources : Array)
--     : Record
--     = type   = "Activity"
--       _label = "Search for " ++ sought
definitionBody :: Parser ([(Span, Text)], [BodyLine])
definitionBody = sym "=" *> blockLines

-- A line of a block, before the block says what its lines make: a doc, or a line of its body
data BlockLine
    = DocLine  Span Text        -- doc "…", the definition's, kept beside its body
    | BodyLine BodyLine         -- a record's line, or an expression

-- A line of a body: a record's line, or an expression
data BodyLine
    = ItemLine (Term.Item Span)   -- key = value, or include r
    | LineOf   (Term.Term Span)   -- an expression, the result

-- A block's lines: its docs, kept apart, and its body, includes and pairs, which make a record,
-- or an expression, the result. Lines that make neither are kept each as it stands, so the
-- definition's checks refuse them as they do.
blockLines :: Parser ([(Span, Text)], [BodyLine])
blockLines = do
    -- A block's lines, each of items separated by ;, so a block may be written on one line
    (s, lines') <- spanned (concat <$> block (onOneLine blockLine))
    let docs  = [ (at, text) | DocLine at text <- lines' ]
        body  = [ line' | BodyLine line' <- lines' ]
        items = [ i | ItemLine i <- body ]
    case length items == length body of
        -- A record's lines, and a where at their column after them, which scopes over them all
        True | not (null body) -> do
                                  record <- whereClause (Term.Record s items)
                                  pure (docs, [LineOf record])
        _otherwise             -> pure (docs, body)

-- include e: the Lisp's inlay in the spelling no binding shadows, include being a keyword
inclusion :: Parser (Term.Item Span)
inclusion = uncurry Term.Include <$> spanned (keyword "include" *> expression)

-- A pair first: a key may be any word, a keyword among them, so doc = … and where = … are
-- pairs, and doc "…" and include r, with no =, the keywords' forms
blockLine :: Parser BlockLine
blockLine = choice
    [ BodyLine . ItemLine <$> pair
    , uncurry DocLine <$> spanned (keyword "doc" *> (stringLiteral <|> prose))
    , BodyLine . ItemLine <$> inclusion
    , BodyLine . LineOf <$> lineExpression ]

-- key = value, its value on the line or a block below it, a record
pair :: Parser (Term.Item Span)
pair = do
    (s, (_, k)) <- try (spanned key <* lookAhead (sym "="))
    Term.Pair s k <$> valueOf

-- After a key: '=' and an expression on its line, or a record's lines below it. A where at the
-- pair's own column is the record's, so the value takes only one right of it.
valueOf :: Parser (Term.Term Span)
valueOf = do
    eqLine <- line
    eqOffset <- getOffset
    sym "="
    after <- line
    case after == eqLine of
        -- A pair after the = on its line is a record nested there, which ( ) must hold
        True  -> do
                 nestedAt <- getOffset
                 nested   <- (True <$ lookAhead (try beginsPair)) <|> pure False
                 when nested (refuseAt nestedAt RecordNestedOnLine)
                 caseOrExpression >>= whereRightOf
        False -> do
                 -- Nothing deeper below the key, the input's end or the next item: no value
                 ref <- asks refCol
                 c   <- column
                 end <- atEnd
                 case end || c <= ref of
                     True  -> refuseAt eqOffset ValueMissing
                     -- A where at the nested record's column, or right of it, is its own, scoping
                     -- over its lines alone; one left of it is the enclosing record's
                     False -> do
                              nested <- recordBelow
                              local (\o -> o { refCol = c }) (whereClause nested)
    where
    whereRightOf e = do
        ref <- asks refCol
        c   <- column
        case c > ref of
            True  -> whereClause e
            False -> pure e

recordBelow :: Parser (Term.Term Span)
recordBelow = uncurry Term.Record <$> spanned (concat <$> block (onOneLine recordLine))

recordLine :: Parser (Term.Item Span)
recordLine = choice
    [ pair
    , inclusion ]


-- An expression on a line of its own: it may go on as a case, its branches below it, or end
-- in a where
lineExpression :: Parser (Term.Term Span)
lineExpression = caseOrExpression >>= whereClause

-- An expression, and if branches follow it, a case on it: x | 1 = "one" | otherwise = "other".
-- A case states no type of its own; the written type around it does, a function's result or an
-- assertion, (x | … ) :: Line.
caseOrExpression :: Parser (Term.Term Span)
caseOrExpression = do
    (s, (subject, branches)) <- spanned $ do
        subject   <- expression
        -- In brackets a | is the next element's, never a branch: a case there is written in ( )
        bracketed <- asks inBrackets
        branches  <- case bracketed of
                         True  -> pure []
                         False -> many branch
        pure (subject, branches)
    pure $ case branches of
        []        -> subject
        _branches -> Term.Case s subject branches

-- e where a = 1 …: the bindings, then e, as the Lisp's let
whereClause :: Term.Term Span -> Parser (Term.Term Span)
whereClause e = do
    clause <- optional . spanned $ do
        at <- column
        whereKeyword
        -- One or more bindings a line, ; between them; the lines aligned at the where's column or
        -- right of it, whatever the block around it, so a where alone on its line has them below
        let whereCol = mkPos (max 1 (unPos at - 1))
        concat <$> local (\o -> o { refCol = whereCol }) (block (onOneLine binding))
    pure $ case clause of
        Nothing            -> e
        Just (s, bindings) -> Term.Where s bindings e
    where
    binding = do
        (s, (_, name)) <- spanned valueName
        value <- valueOf
        pure (s, name, value)

    -- A where closes the expression at whose column it stands, so it alone may stand there,
    -- as well as right of it
    whereKeyword = do
        ref <- asks refCol
        c <- column
        guard (c >= ref)
        void (try (string "where" <* notFollowedBy (satisfy identChar)) <* sc)

-- | head = result
branch :: Parser (Term.Branch Span)
branch = do
    (s, (h, result)) <- spanned $ do
        sym "|"
        h <- caseHead
        sym "="
        result <- expression
        pure (h, result)
    pure (Term.Branch s h result)

caseHead :: Parser (Term.CaseHead Span)
caseHead = choice
    [ Term.Otherwise . fst <$> spanned (keyword "otherwise")
    , arrayPattern
    , uncurry Term.BinderHead <$> binderHole
    , Term.TypeHead <$> typeExpr ]

-- An array pattern: each element a binder, ?x, ?..rest last; a literal, its element equal to it;
-- or an array pattern, its element matched by it. [ 6 | ?x ], [ [ 1 | ?b ] | ?..rest ]
arrayPattern :: Parser (Term.CaseHead Span)
arrayPattern = uncurry Term.ArrayPat <$> elements
    where
    elements = spanned (sym "[" *> (patternElement `sepBy` sym "|") <* sym "]")

    patternElement = choice
        [ uncurry Term.PatBinder <$> binderHole
        , uncurry Term.PatNested <$> elements
        , literal (Term.Str <$> stringLiteral)
        , literal (Term.Num <$> number)
        , literal (Term.Bool True  <$ keyword "true")
        , literal (Term.Bool False <$ keyword "false") ]

    literal p = uncurry Term.PatLit <$> spanned p

-- ?x or ?..rest, with its span: a binder where a pattern or a type is read
binderHole :: Parser (Span, Text)
binderHole = spanned . token' $ do
    start        <- getOffset
    (dots, name) <- try ((,) <$> (char '?' *> optional (string "..")) <*> lowerPart)
    written      <- reservedName start name
    pure (maybe "?" (const "?..") dots <> internal written)


-- Expressions, loosest first

expression :: Parser (Term.Term Span)
expression = lambda <|> asserted

-- fn x y => e. λ, its sign, is kept for the form to come, its body after a dot as every binder's
-- is, λx. e, so λ x => e is refused at the λ, pointing to fn
lambda :: Parser (Term.Term Span)
lambda = do
    (s, (params, body)) <- spanned $ do
        start <- getOffset
        choice
            [ keyword "fn"
            , keyword "λ" *> (setOffset start *> fail (T.unpack lambdaKept)) ]
        params <- some fnParameter
        sym "=>"
        body <- expression
        pure (params, body)
    pure (Term.Fn s params body)
    where
    -- A name, or a name typed as a definition's parameter is, (n : Number): asserted of the
    -- argument, as the Lisp's <n ⊢ number> is
    fnParameter = choice
        [ do
              (s, (name, written)) <- spanned $ do
                  try (sym "(" <* lookAhead (key *> sym ":"))
                  (_, name) <- valueName <* sym ":"
                  written <- typeExpr
                  sym ")"
                  pure (name, written)
              pure (Term.Typed s name written)
        , leafParam <$> spanned valueName ]

    leafParam (s, (_, name)) = Term.Plain s name

-- e :: T
asserted :: Parser (Term.Term Span)
asserted = do
    (s, (e, offset, written)) <- spanned $ do
        e       <- piped
        offset  <- getOffset
        written <- optional (sym "::" *> spanned typeExpr)
        pure (e, offset, written)
    case written of
        Nothing -> pure e

        -- empty :: T: the empty value of T's kind, made so at T's place, and T asserted of it where
        -- T says more than its kind, Record k ↦ P failing for the key it lacks
        Just (at, t) | isEmptyMark e
            -> case typeEmptyKind t of
                   Nothing                 -> refuseAt offset EmptyTagUnread
                   Just kind | plainKind t -> pure (Term.Empty at kind)
                             | otherwise   -> pure (Term.Assert s (Term.Empty at kind) t)

        Just (_, t)
            -> pure (Term.Assert s e t)
    where
    -- A type that is its kind and no more, Record or Array alone
    plainKind = \case
        Term.TRecord _ _        [] -> True
        Term.TName   _ "record"    -> True
        Term.TName   _ "array"     -> True
        _more                      -> False

    isEmptyMark = \case
        Term.EmptyMark _ -> True
        _notEmpty        -> False

-- The mark empty is read as until a written type gives its kind; it cannot be written
emptyMark :: Text
emptyMark = "%empty"

-- The empty value a written type makes: the empty record for a record type, the empty array for
-- an array type, as the Lisp's (make record) and (make array); a type that is plainly neither,
-- or a refinement, whose kind is the lattice's to say, is not read yet
emptyOf :: S.Expr -> Maybe S.Expr
emptyOf t = made <$> emptyKind t
    where
    pos  = S.exprPos t
    made = \case
        Term.EmptyRecord -> S.Form pos [S.Symbol pos "make", S.Symbol pos "record"]
        Term.EmptyArray  -> S.Form pos [S.Symbol pos "make", S.Symbol pos "array"]

-- The kind of the empty value a written type makes, as 'emptyKind' reads it as S.Expr: a closed
-- record type with maplets, written (%closed (record …)), makes none
typeEmptyKind :: Term.TypeTerm Span -> Maybe Term.EmptyKind
typeEmptyKind = \case
    Term.TRecord _ _                      []  -> Just Term.EmptyRecord
    Term.TRecord _ R.Open                 _   -> Just Term.EmptyRecord
    Term.TName   _ "record"                   -> Just Term.EmptyRecord
    Term.TName   _ "array"                    -> Just Term.EmptyArray
    Term.TApply  _ (Term.TName _ "array") [_] -> Just Term.EmptyArray
    _notPlainly                               -> Nothing

-- The kind of the empty value a written type makes, as 'emptyOf' reads it
emptyKind :: S.Expr -> Maybe Term.EmptyKind
emptyKind = \case
    S.Symbol _ "record"                    -> Just Term.EmptyRecord
    S.Form _ (S.Symbol _ "record" : _ : _) -> Just Term.EmptyRecord
    S.Symbol _ "array"                     -> Just Term.EmptyArray
    S.Form _ [S.Symbol _ "array", _]       -> Just Term.EmptyArray
    _notPlainly                            -> Nothing

-- e |> f a |> g, and e with k = v with l = w: each a step of one threading, as the Lisp's ->. A
-- threading of withs alone is one with of their pairs.
piped :: Parser (Term.Term Span)
piped = do
    (s, (first, steps)) <- spanned ((,) <$> operation <*> many step)
    pure $ case steps of
        []                   -> first
        _ | all isWith steps -> Term.With s first [ set | Term.StepWith set <- steps ]
          | otherwise        -> Term.Pipe s first steps
    where
    step = choice
        [ do infixSym "|>"; Term.StepCall <$> application
        -- with, then a key: a with followed by = is itself a key, the next pair's, so the step is
        -- taken back
        , do (at, (keyAt, k, v)) <- spanned $ do
                 (keyAt, (_, k)) <- try (infixKeyword "with" *> spanned key)
                 sym "="
                 v <- operation
                 pure (keyAt, k, v)
             pure (Term.StepWith (Term.WithPair at keyAt k v)) ]

    isWith = \case
        Term.StepWith _ -> True
        Term.StepCall _ -> False

-- Operands joined by operators, grouped by the partial order (see 'order'): two operators side by
-- side group as the order says, and with no order between them the parser stops. ∈ takes a type.
operation :: Parser (Term.Term Span)
operation = do
    (s, (first, rest)) <- spanned $ do
        first <- application
        rest  <- many $ try $ do
            -- 'key =' begins an item, as in 'application': @ is an operator's character, so @id = is
            -- never the operator @ given id
            notFollowedBy (try (key >> sym "="))
            (opSpan, name) <- spanned operatorName
            -- A '>' with nothing after it closes a set-builder, so the operator is taken back
            operand <- case name of
                           "in" -> Term.Asked <$> typeExpr
                           _    -> Term.Operand <$> application
            pure (Term.Operator opSpan name, operand)
        pure (first, rest)
    -- Read flat: the grouping pass, which knows every operator's declared order, groups it
    pure $ case rest of
        []        -> first
        _operands -> Term.Chain s first rest

-- An operator, in the compiler's spelling: the words and, or and in (∈ too), or a run of the
-- operator characters that is no structural sign; the comparisons spelt eq, neq, lt, leq, gt, geq
operatorName :: Parser Text
operatorName = choice
    [ "or"  <$ infixKeyword "or"
    , "and" <$ infixKeyword "and"
    , "in"  <$ (infixSym "∈" <|> infixKeyword "in")
    , internalOperator <$> infixToken' (try operatorToken) ]

-- A run of operator characters, but the signs the grammar keeps for itself
operatorToken :: MonadParsec Layout Text m => m Text
operatorToken = do
    written <- takeWhile1P (Just "an operator") isOperatorChar
    guard (written `notElem` structural)
    pure written
    where
    structural = ["=", "->", "↦", "=>", "::", ":", "..", "---", "∈"]

-- The ASCII operator characters as listed, | among none of them, it separating; and beyond ASCII,
-- Unicode's mathematical symbols, ∪ ∩ ⊕, but ∈, the word in's sign
isOperatorChar :: Char -> Bool
isOperatorChar c
    | c < '\x80' = c `elem` ("+-*/<>=!&^%~?@$.:" :: String)
    | otherwise  = generalCategory c == MathSymbol && c /= '∈'

-- An operator as the compiler spells it: the comparisons by their names, any other as written
internalOperator :: Text -> Text
internalOperator = \case
    "=="  -> "eq"
    "!="  -> "neq"
    "<"   -> "lt"
    "<="  -> "leq"
    ">"   -> "gt"
    ">="  -> "geq"
    other -> other

-- A problem raised where it is, not where the parser has got to
refuseAt :: MonadParsec Layout Text m => Int -> Layout -> m a
refuseAt offset problem = parseError (FancyError offset (Set.singleton (ErrorCustom problem)))

-- Application by juxtaposition; a record's lines below, deeper, as the last argument of a
-- function's name standing alone at its line's end
application :: Parser (Term.Term Span)
application = do
    (s, (f, all')) <- spanned $ do
        headLine <- line
        headOffset <- getOffset
        f <- atom
        -- 'key =' always begins an item, never an argument: = is an item marker
        args <- many (notFollowedBy (try (key >> sym "=")) *> atom)
        -- A literal is never applied: the parser stops rather than read it as elements or a call
        when (isLiteral f && not (null args)) (refuseAt headOffset LiteralApplied)
        -- Nor is a function written in place, whose arguments would otherwise be dropped
        when (isFn f && not (null args)) (refuseAt headOffset FnApplied)
        nextLine <- line
        let alone = null args && nextLine > headLine && isName f
        blockArgument <- case alone of
                             True  -> optional recordBelowDeeper
                             False -> pure Nothing
        pure (f, args <> maybe [] pure blockArgument)
    pure $ case all' of
        []    -> f
        _args -> Term.Apply s f all'
    where
    -- empty is a name to these checks, as the mark it was read as
    isName = \case
        Term.Name      _ _ -> True
        Term.EmptyMark _   -> True
        _notAName          -> False

    isLiteral = \case
        Term.Lit _ _ -> True
        _notOne      -> False

    isFn = \case
        Term.Fn _ _ _ -> True
        _notAFn       -> False

    recordBelowDeeper = do
        ref <- asks refCol
        c <- column
        guard (c > ref)
        local (\o -> o { itemStart = -1 }) recordBelow

atom :: Parser (Term.Term Span)
atom = choice
    -- empty, its kind not yet given: a written type gives it (see 'emptyOf'), or it is refused
    [ leaf (\s () -> Term.EmptyMark s)               (keyword "empty")
    , leaf (\s t  -> Term.Lit s (Term.Str t))        stringLiteral
    , leaf (\s n  -> Term.Lit s (Term.Num n))        number
    , leaf (\s () -> Term.Lit s (Term.Bool True))    (keyword "true")
    , leaf (\s () -> Term.Lit s (Term.Bool False))   (keyword "false")
    , leaf (\s t  -> Term.Lit s (Term.Str t))        prose
    , array
    , leaf (\s (_, name) -> Term.Name s name)        operatorRef
    , inlineRecord
    -- A refinement given as a value, an argument to a parameter of Refinement: a type's name,
    -- asks Number, or a type in ( ) beginning with one, asks (Gt 3), ok (Number ∪ Text) 1. A
    -- value's name is never capitalised, so none is read two ways; a type beginning with a
    -- value's name, a or "x", is given by a refinement's name.
    , try (sym "(" *> lookAhead typeName) *> spanned typeExpr <* sym ")" >>= uncurry givenType
    , grouped
    , leaf (\s (_, name) -> Term.Name s name)        valueName
    , leaf givenNamed                                typeName ]
    where
    -- ( e ), ( e where a = 1  b = 2 ): a where after any expression; or a case, ( x | 1 = "one" … ),
    -- which an assertion around it states the type of
    -- Once ( is read here it is a group: an error inside it is the group's, never taken back to
    -- the ( as no atom
    grouped = sym "(" *> local (\o -> o { inBrackets = False }) (caseOrExpression >>= whereClause) <* sym ")"

-- A type written as a value: a refinement of the program's by its name alone, Big, its closure,
-- asked where it is defined; any other, Number or Gt 1, the type, read here
givenAsValue :: S.Expr -> S.Expr
givenAsValue written = case S.readType written of
    Right (R.Named (R.RDefined _)) -> written
    Right ty                       -> S.TypeValue (S.exprPos written) ty
    Left _notAType                 -> written

-- A type in ( ) written as a value, as 'givenAsValue' reads it: the program's refinement by its
-- name, or what is no type, kept as written; any other type the type
givenType :: Span -> Term.TypeTerm Span -> Parser (Term.Term Span)
givenType s written = do
    e <- loweredType written
    pure $ case givenAsValue e of
        S.TypeValue _ ty -> Term.Given s ty
        _asWritten       -> Term.UnreadType written

-- A type's name written as a value, as 'givenAsValue' reads it: the program's refinement by its
-- name, any other the type
givenNamed :: Span -> (SourcePos, Text) -> Term.Term Span
givenNamed s (pos, name) = case givenAsValue (S.Symbol pos name) of
    S.TypeValue _ ty -> Term.Given s ty
    _itsName         -> Term.Name s name

-- ( k = v  l = w ): a record on one line, its pairs ended where the next key = begins, an include
-- first if it has one
inlineRecord :: Parser (Term.Term Span)
inlineRecord = do
    (s, items) <- spanned $ do
        _ <- try (sym "(" <* lookAhead (try (key >> sym "=") <|> keyword "include"))
        items <- local (\o -> o { inBrackets = False }) (onOneLine (inlinePair <|> inclusion))
        semicolonForgotten
        sym ")"
        pure items
    pure (Term.Record s items)
    where
    inlinePair = do
        (s, (_, k)) <- try (spanned key <* lookAhead (sym "="))
        sym "="
        Term.Pair s k <$> expression


-- prose | text, each later line's bar in the first's column, folded as the Lisp's prose is
prose :: Parser Text
prose = do
    keyword "prose"
    c <- column
    _ <- token' (char '|')
    first <- takeWhileP Nothing (/= '\n')
    rest <- many (try (do
                        void (char '\n')
                        void (takeWhileP Nothing (== ' '))
                        c' <- sourceColumn <$> getSourcePos
                        guard (c' == c)
                        void (char '|')
                        takeWhileP Nothing (/= '\n')))
    sc
    pure (foldProse (first : rest))

-- [ a | b ], or elements down the page between ---: the Lisp's (make array a b). An element of
-- pairs is one record. [1 .. n], Haskell's range, the whole numbers from one to the other, the
-- Lisp's (1..n), is told by the .. after its first element, which is read once: an array read
-- whole and then again as a range would read an array within it four times, and one n deep 2^n
array :: Parser (Term.Term Span)
array = do
    (s, made) <- spanned $ do
        sym "["
        first <- optional inside
        case first of
            Just [start] -> (sym ".." *> range start) <|> elements [start]
            Just firsts  -> elements firsts
            Nothing      -> elements []
    pure (made s)
    where
    inside = local (\o -> o { inBrackets = True }) element

    -- The rest of an array, after its first element and each separator
    elements firsts = do
        rest <- many ((sym "---" <|> sym "|") *> inside)
        sym "]"
        pure (\s -> Term.Array s (firsts <> concat rest))

    range start = do
        end <- expression
        sym "]"
        pure (\s -> Term.Range s start end)

    element = literalRun <|> (pure <$> recordElement) <|> (pure <$> expression)

    -- Literals side by side, and nothing else up to the next separator: each an element, a
    -- literal never being applied
    literalRun = try $ do
        literals <- some literalAtom
        guard (length literals >= 2)
        _ <- lookAhead (sym "|" <|> sym "---" <|> sym "]")
        pure literals
    literalAtom = choice
        [ leaf (\s t  -> Term.Lit s (Term.Str t))      stringLiteral
        , leaf (\s n  -> Term.Lit s (Term.Num n))      number
        , leaf (\s () -> Term.Lit s (Term.Bool True))  (keyword "true")
        , leaf (\s () -> Term.Lit s (Term.Bool False)) (keyword "false") ]
    -- A record's lines, begun by a pair or an include
    recordElement = do
        _ <- try (lookAhead (try (key >> sym "=") <|> keyword "include"))
        recordBelow


-- Types, written as the Lisp writes them, for S.readType

typeExpr :: Parser (Term.TypeTerm Span)
typeExpr = do
    first <- spanned meet
    rest  <- many (sym "∪" *> spanned meet)
    pure (snd (foldl (joined Term.TUnion) first rest))

meet :: Parser (Term.TypeTerm Span)
meet = do
    first <- spanned appliedType
    choice
        [ do b <- sym "∖" *> spanned appliedType
             pure (snd (joined Term.TMinus first b))
        , do rest <- many (sym "∩" *> spanned appliedType)
             pure (snd (foldl (joined Term.TInter) first rest)) ]

-- Two types joined by a sign, spanning both
joined :: (Span -> Term.TypeTerm Span -> Term.TypeTerm Span -> Term.TypeTerm Span)
       -> (Span, Term.TypeTerm Span) -> (Span, Term.TypeTerm Span) -> (Span, Term.TypeTerm Span)
joined make (Span start _, a) (Span at size, b) = (s, make s a b)
    where
    s = Span start (at + size - start)

-- Array a, Gt 1600, Vector a n: a type applied to its arguments. Has takes a key, data, read as
-- a record type's keys are, Has classified_as, never as a value's name. A value's name is a type
-- alone, given nothing, a type variable or a value's singleton, a or count
appliedType :: Parser (Term.TypeTerm Span)
appliedType = choice
    -- a value's name, but not a qualifier: text/Contains is a type of the module text
    [ leafType (\s (_, name) -> Term.TName s name) (try (valueName <* notFollowedBy (char '/')))
    , do (s, made) <- spanned $ do
             f <- typeAtom
             case f of
                 Term.TName at "has" -> do
                     (keyAt, (_, k)) <- spanned key
                     pure (\_ -> Term.THas at keyAt k)
                 _other              -> do
                     args <- many typeArgument
                     pure $ \s -> case args of
                         []     -> f
                         _given -> Term.TApply s f args
         pure (made s) ]
    where
    -- 'key ↦' begins a record type's next maplet, and 'key =' a record's next pair, never an
    -- argument; in a definition's header no pair follows, its = the body's
    typeArgument = do
      pairs <- asks pairsAhead
      notFollowedBy (try (key >> (mapletSign <|> sym "->" <|> (guard pairs *> sym "="))))
      choice
        [ leafType (\s (_, name) -> Term.TName s name) typeName
        , typeLiteral
        , leafType (\s (_, name) -> Term.TName s name) valueName
        , try (sym "(" *> typeExpr <* sym ")")
          -- A value computed, Gt (limit + 1): a type's argument is a value, and an expression
          -- one, its singleton as any value's. A type is read as it is parsed, before a module's
          -- chains are grouped, so its operators are grouped here, by the built-ins' order; one
          -- of another's is left for the grouping pass. Grouped as S.Expr, so it crosses the
          -- bridge until fixity is read on Term.
        , try (sym "(" *> local (\o -> o { pairsAhead = True }) computed <* sym ")") ]

    computed = do
        e <- expression >>= lowered
        pure (Term.TUnconverted (either (const e) id (groupExpr builtinFixities e)))

-- A node of a type made of what a parser reads and its span
leafType :: (Span -> a -> Term.TypeTerm Span) -> Parser a -> Parser (Term.TypeTerm Span)
leafType make p = uncurry make <$> spanned p

-- A literal, its singleton, as any value written in a type is
typeLiteral :: Parser (Term.TypeTerm Span)
typeLiteral = choice
    [ leafType (\s t  -> Term.TLit s (Term.Str t))      stringLiteral
    , leafType (\s n  -> Term.TLit s (Term.Num n))      number
    , leafType (\s () -> Term.TLit s (Term.Bool True))  (keyword "true")
    , leafType (\s () -> Term.TLit s (Term.Bool False)) (keyword "false") ]

typeAtom :: Parser (Term.TypeTerm Span)
typeAtom = choice
    [ recordType
    , leafType (\s (_, name) -> Term.TName s name) typeName
    , typeLiteral
    , uncurry Term.TBinder <$> binderHole
    , typedBinder
      -- ( and no binder after it opens a type, so an error inside is the inner type's, where it is
    , sym "(" *> typeExpr <* sym ")" ]

-- Record, then its maplets, key ↦ Type, one a line and aligned, and .. last if it is open: the
-- records with exactly these keys, or with .. at least them, the Lisp's (record <k ↦ p> …),
-- which is always open. A closed one is marked (%closed (record …)). Record alone is every record.
recordType :: Parser (Term.TypeTerm Span)
recordType = do
    (s, maplets) <- spanned $ do
        _ <- token' (try (string "Record" <* notFollowedBy (satisfy (\c -> isAlphaNum c || c == '-'))))
        -- One or more maplets a line, ; between them, .. last if it is open; the lines aligned
        concat <$> option [] (block mapletLine)
    let openness = case any isNothing maplets of
                       True  -> R.Open
                       False -> R.Closed
    pure (Term.TRecord s openness [ m | Just m <- maplets ])
    where
    mapletLine = choice
        [ do written <- onOneLine maplet
             end     <- optional openEnd
             pure (written <> maybe [] pure end)
        , pure <$> openEnd ]

    maplet = do
        (s, (_, k)) <- try (spanned key <* lookAhead (mapletSign <|> sym "->" <|> sym "|>"))
        mapletSign <|> mapletSlip
        Just . Term.Maplet s k <$> typeExpr
    -- .., right before a set-builder's > too, <r ∈ Record : r ∈ Record k ↦ Text ..>
    openEnd = Nothing <$ token' (try (string ".." <* notFollowedBy (oneOf (filter (/= '>') operatorChars))))

-- (?n : T): a value of T, named n where the type is checked
typedBinder :: Parser (Term.TypeTerm Span)
typedBinder = try $ do
    (s, (holeAt, hole, ty)) <- spanned $ do
        sym "("
        (holeAt, hole) <- binderHole
        sym ":"
        ty <- typeExpr
        sym ")"
        pure (holeAt, hole, ty)
    pure (Term.TTyped s holeAt hole ty)

-- A written type as S.Expr where the parser reads it: a type given as a value, read as a type by
-- S.readType, until a TypeTerm is read as a type itself
loweredType :: Term.TypeTerm Span -> Parser S.Expr
loweredType written = (`lowerType` written) <$> placement
