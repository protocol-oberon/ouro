{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

-- The parser of ML Ouro: the source read by its layout into the surface tree the Lisp's parser
-- builds, the same 'S.Expr' for each form, so Canon, the analysis and the engine read either
-- alike (the switch's rule 0). The note's "The grammar, in EBNF" is its grammar.
--
-- Layout is read by columns, as the offside rule has it: every token stands right of the item it
-- belongs to, but the item's first, and a block's items stand at the column of the first. No
-- layout tokens are made.
--
-- Names are read into the compiler's own spelling: a value's snake_case into kebab-case,
-- to_string as to-string, and a type's Kebab-case into lower case, Aat-term as aat-term. Both
-- are one to one, so an ML program is the very tree of its Lisp twin. Keys are data, kept as
-- they are written.
module Data.Ouro.ML.Parser
( parseModule
, parseText
  -- * The partial order of operators, which the printer writes by
, Family (..)
, familyOf
, tighter
) where

import           Control.Monad               (guard, void, when)
import           Control.Monad.Reader        (ReaderT, ask, asks, lift, local, runReaderT)
import           Data.Char                   (isAlphaNum, isDigit, isLower, isUpper, toLower)
import           Data.Foldable               (traverse_)
import           Data.List.NonEmpty          (NonEmpty (..))
import           Data.Ouro.Error.Diagnostics (lexicalError)
import           Data.Ouro.Error.Types       (OuroError (..))
import           Data.Ouro.Lisp.Function     (checkParams, functionBody, functionDoc, graphBody,
                                              refinementParams, refinementResult)
import           Data.Ouro.Lisp.Module.Types (FunctionKind (..), HigherExpression (..), Import (..),
                                              Module, SomeFunction (..))
import           Data.Ouro.Lisp.Parser       (ParsedDecl (..), buildModuleRegistry, checkExports, foldProse)
import qualified Data.Ouro.Lisp.Surface      as S
import qualified Data.Ouro.Refinement.Type   as R
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Text.Megaparsec             hiding (parse)
import qualified Text.Megaparsec             as M
import           Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer  as L


-- What a token must stand right of: the column of the item it belongs to, and where that item
-- began, whose first token stands at that column
data Offside = Offside
    { refCol    :: Pos
    , itemStart :: Int
    }

type Parser = ReaderT Offside (Parsec Layout Text)


-- Where the parser stops rather than guess, each in its own words: a line out of its block, by
-- columns; two operators with no order between them; a literal applied to what follows it
data Layout
    = Misaligned Pos Pos
    | Unrelated Text Text
    | LiteralApplied
    | EmptyTagUnread
    deriving (Eq, Ord, Show)

instance ShowErrorComponent Layout where
    showErrorComponent = \case
        Misaligned found expected
            -> "This line is at column " <> show (unPos found) <> ", but the lines of the block above it are at column "
                   <> show (unPos expected) <> ": it belongs to none of them. Perhaps move it to column " <> show (unPos expected) <> "."
        Unrelated first second
            -> T.unpack first <> " and " <> T.unpack second <> " have no order between them, so which applies first is not "
                   <> "guessed. Perhaps group one with ( ): (a " <> T.unpack first <> " b) " <> T.unpack second <> " c, or a "
                   <> T.unpack first <> " (b " <> T.unpack second <> " c)."
        LiteralApplied
            -> "A literal is never applied, so this is no call. Perhaps separate the elements with |, [ 1 | x | 2 ], "
                   <> "or group a call with ( ), [ 1 | (x 2) ]; a run of literals alone needs neither, [ 1 2 3 ]."
        EmptyTagUnread
            -> "empty takes its kind from a record or array type written beside it: empty :: Record, empty :: Array. "
                   <> "A refinement as its type, whose kind the lattice says, is not read yet."


-- A definition as written, before the compiler's checks of it: a let's name, parameters,
-- written result type, and lines (its doc, then its body), or an import or an export, read
data Written
    = WrittenLet SourcePos Text [WrittenParam] (Maybe S.Expr) [S.Expr]
    | WrittenRefinement SourcePos Text [WrittenParam] (Maybe Text) RefinementBody
    | WrittenDecl ParsedDecl

-- A refinement's body: a set-builder, <x ∈ T : φ>, its subject named, or a type alone, a
-- refinement true by its signature
data RefinementBody
    = SetBuilder SourcePos Text S.Expr S.Expr
    | TypeAlone S.Expr

-- A parameter: its name, and its type as written, if it has one
data WrittenParam = WrittenParam Text (Maybe S.Expr)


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
    case M.parse (runReaderT topLevel (Offside (mkPos 1) 0)) file source of
        Right written -> traverse declared written
        Left bundle   -> Left (firstError bundle)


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


-- A let, checked and declared: with parameters a procedure; without, a constant, or a document
-- when its written type is Document
declared :: Written -> Either OuroError ParsedDecl
declared = \case
    WrittenDecl decl
        -> Right decl

    WrittenLet pos name written result writtenLines
        -> do
           params     <- traverse parameterOf written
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
                      pure (PFunction (SomeFunction (Function ProcedureKind pos name doc params resultType (S.Form pos [body]))))

    -- A refinement: its subject first, then its arguments, as the Lisp's define/refinement. A
    -- type alone names no subject, and is the subject's type, with no body; its subject is
    -- named %subject, which no program can write.
    WrittenRefinement pos name written doc writtenBody
        -> do
           arguments <- traverse parameterOf written
           (subject, results) <- case writtenBody of
               SetBuilder _ subjectName domain condition
                   -> do
                      ty <- requirementOf domain
                      pure (S.Param subjectName (Just ty) Nothing, [condition])
               TypeAlone domain
                   -> do
                      ty <- requirementOf domain
                      pure (S.Param "%subject" (Just ty) Nothing, [])
           let params = subject : arguments
           checkParams pos params
           refinementParams name pos params
           resultType <- refinementResult pos Nothing
           body <- case results of
                       []      -> pure []
                       written' -> pure <$> functionBody name pos written'
           pure (PFunction (SomeFunction (Function RefinementKind pos name doc params resultType (S.Form pos body))))
    where
    parameterOf (WrittenParam name ty) = (\t -> S.Param name t Nothing) <$> traverse requirementOf ty

    typedEmpty result = \case
        S.Symbol at' mark
            | mark == emptyMark
            , Just t <- result
            -> maybe (Left (OuroError at' (lexicalError (T.pack (showErrorComponent EmptyTagUnread))))) Right (emptyOf t)
        other
            -> Right other

    untypedEmpty = \case
        S.Symbol at' mark
            | mark == emptyMark
            -> Left (OuroError at' (lexicalError "empty takes its kind from a type written beside it. Perhaps empty :: Record, or empty :: Array, or the definition's type: let r : Record = empty."))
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

sc :: Parsec Layout Text ()
sc = L.space space1 empty (L.skipBlockCommentNested "(*" "*)")

here :: Parser SourcePos
here = lift getSourcePos

column, line :: Parser Pos
column = sourceColumn <$> here
line   = sourceLine <$> here

-- A token: right of its item's column, or its item's first
token' :: Parsec Layout Text a -> Parser a
token' p = do
    Offside ref start <- ask
    offset <- lift getOffset
    c <- column
    when (c <= ref && offset /= start) (fail ("this line is at column " <> show (unPos c) <> ", not right of " <> show (unPos ref)))
    lift (p <* sc)

-- A block: items aligned at the column of the first, each item's tokens right of it
block :: Parser a -> Parser [a]
block item = do
    ref <- asks refCol
    c0  <- column
    guard (c0 > ref)
    let one = do
            offset <- lift getOffset
            local (const (Offside c0 offset)) item
    first <- one
    -- The column is read without consuming, so an error inside an item is never taken back
    rest  <- many (column >>= guard . (== c0) >> one)
    misaligned ref c0
    pure (first : rest)

-- After a block: a line beginning an item, right of the item around the block but not at the
-- block's column, belongs to no block, and is an error in layout's terms
misaligned :: Pos -> Pos -> Parser ()
misaligned ref c0 = do
    c <- column
    startsItem <- lift (succeeds itemStart')
    when (c > ref && c /= c0 && startsItem) (lift (customFailure (Misaligned c c0)))
    where
    succeeds p = (True <$ lookAhead (try p)) <|> pure False
    itemStart' = void (string "include" <* notFollowedBy (satisfy identChar))
             <|> void (takeWhile1P Nothing (\x -> identChar x || x == '@' || x == ':') *> sc *> char '=' *> notFollowedBy (oneOf ("=>" :: String)))


-- Words and signs

operatorChars :: [Char]
operatorChars = "=:|<>+-*/!∩∪∖∈."

sym :: Text -> Parser ()
sym s = void (token' (try (string s <* notFollowedBy (oneOf operatorChars))))

keywords :: [Text]
keywords = [ "let", "refinement", "import", "export", "include", "doc", "prose", "fn", "where", "with"
           , "and", "or", "otherwise", "in", "true", "false", "empty" ]

keyword :: Text -> Parser ()
keyword w = void (token' (try (string w <* notFollowedBy (satisfy identChar))))

identChar :: Char -> Bool
identChar c = isAlphaNum c || c == '_'

-- One part of a value's name: snake_case
lowerPart :: Parsec Layout Text Text
lowerPart = do
    c  <- satisfy isLower
    cs <- takeWhileP Nothing identChar
    pure (T.cons c cs)

-- A value's name, maybe qualified, in the compiler's spelling: linked_art/base is linked-art/base
valueName :: Parser (SourcePos, Text)
valueName = do
    pos <- here
    name <- token' . try $ do
        parts <- lowerPart `sepBy1` try (char '/' <* lookAhead (satisfy isLower))
        let written = T.intercalate "/" parts
        guard (written `notElem` keywords)
        pure written
    pure (pos, internal name)

-- snake_case into kebab-case, part by part
internal :: Text -> Text
internal = T.map (\c -> case c of '_' -> '-'; other -> other)

-- A type's name, Kebab-case, maybe qualified, in the compiler's spelling: Aat-term is aat-term
typeName :: Parser (SourcePos, Text)
typeName = do
    pos <- here
    name <- token' . try $ do
        qualifiers <- many (try (lowerPart <* char '/'))
        c  <- satisfy isUpper
        cs <- takeWhileP Nothing (\x -> isAlphaNum x || x == '-')
        pure (T.intercalate "/" (map internal qualifiers <> [T.cons (toLower c) cs]))
    pure (pos, name)

-- A key, as written: keys are data
key :: Parser (SourcePos, Text)
key = do
    pos <- here
    k <- token' . try $ do
        c  <- satisfy (\x -> isLower x || x == '_' || x == '@')
        cs <- takeWhileP Nothing (\x -> identChar x || x == ':')
        pure (T.cons c cs)
    pure (pos, k)

stringLiteral :: Parser Text
stringLiteral = token' (char '"' *> (T.pack <$> manyTill character (char '"')))
    where
    character = (char '\\' *> escaped) <|> anySingle
    escaped   = choice [ '\n' <$ char 'n', '\t' <$ char 't', anySingle ]

number :: Parser Double
number = token' . try $ do
    whole    <- takeWhile1P Nothing isDigit
    fraction <- optional (try (char '.' *> takeWhile1P Nothing isDigit))
    notFollowedBy (satisfy identChar)
    pure (read (T.unpack whole <> maybe "" (("." <>) . T.unpack) fraction))


-- A module

topLevel :: Parser [Written]
topLevel = lift sc *> many (do offset <- lift getOffset; local (const (Offside (mkPos 1) offset)) top) <* lift eof

top :: Parser Written
top = choice [importDecl, exportDecl, letDecl, refinementDecl]

-- import linked_art/base
importDecl :: Parser Written
importDecl = do
    pos <- here
    keyword "import"
    (_, path) <- valueName
    pure (WrittenDecl (PImport (Import pos path Nothing)))

-- export, then the names it offers, one a line, aligned under the first
exportDecl :: Parser Written
exportDecl = do
    pos <- here
    keyword "export"
    names <- block valueName
    pure (WrittenDecl (PExport pos [ (name, at') | (at', name) <- names ]))

-- let name params : Type = body
letDecl :: Parser Written
letDecl = do
    pos <- here
    keyword "let"
    (_, name) <- valueName
    params    <- many parameter
    result    <- optional (sym ":" *> typeExpr)
    WrittenLet pos name params result <$> definitionBody

-- refinement Name params = body: its doc, if it has one, then a set-builder or a type, on the
-- line or a block below it
refinementDecl :: Parser Written
refinementDecl = do
    pos <- here
    keyword "refinement"
    (_, name) <- typeName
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
                 offset <- lift getOffset
                 local (const (Offside c offset)) $ do
                     doc <- optional (keyword "doc" *> (stringLiteral <|> prose))
                     -- The body on the doc's column, its first token there
                     bodyOffset <- lift getOffset
                     body <- local (\o -> o { itemStart = bodyOffset }) refinementBody
                     pure (doc, body)
    pure (WrittenRefinement pos name params doc body)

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

-- A parameter: (name : Type), (Type-name : Refinement) for a type given as an argument, or a
-- name alone, untyped
parameter :: Parser WrittenParam
parameter = choice
    [ try $ do
          sym "("
          (_, name) <- valueName <|> typeName
          sym ":"
          written <- typeExpr
          sym ")"
          pure (WrittenParam name (Just written))
    , (\(_, name) -> WrittenParam name Nothing) <$> valueName ]

-- '=' and what a definition gives: an expression on its line, or a block below it, deeper: a
-- doc first, then a record's lines, or one expression
definitionBody :: Parser [S.Expr]
definitionBody = do
    eqLine <- line
    sym "="
    after <- line
    case after == eqLine of
        True  -> pure <$> lineExpression
        False -> blockLines

-- A block's lines: a doc, includes and pairs, which make a record, or an expression, the result
blockLines :: Parser [S.Expr]
blockLines = do
    pos <- here
    items <- block blockLine
    let (docs, rest) = (filter isDoc items, filter (not . isDoc) items)
    pure $ case all isRecordLine rest of
        True  | not (null rest) -> docs <> [S.Form pos rest]
        _otherwise              -> docs <> rest

isRecordLine :: S.Expr -> Bool
isRecordLine = \case
    S.Form _ (S.Symbol _ "%attr" : _)  -> True
    S.Form _ (S.Symbol _ "%inlay" : _) -> True
    _other                             -> False

-- include e: the Lisp's inlay in the spelling no binding shadows, include being a keyword
included :: Parser S.Expr
included = do
    pos <- here
    keyword "include"
    e <- expression
    pure (S.Form pos [S.Symbol pos "%inlay", e])

-- A pair first: a key may be any word, a keyword among them, so doc = … and where = … are
-- pairs, and doc "…" and include r, with no =, the keywords' forms
blockLine :: Parser S.Expr
blockLine = choice
    [ pair
    , do pos <- here
         keyword "doc"
         text <- stringLiteral <|> prose
         pure (S.Form pos [S.Symbol pos "doc", S.Literal pos (S.Str text)])
    , included
    , lineExpression ]

-- key = value, its value on the line or a block below it, a record
pair :: Parser S.Expr
pair = do
    (pos, k) <- try (key <* lookAhead (sym "="))
    value <- valueOf
    pure (S.Form pos [S.Symbol pos "%attr", S.Literal pos (S.Str k), value])

-- After a key: '=' and an expression on its line, or a record's lines below it
valueOf :: Parser S.Expr
valueOf = do
    eqLine <- line
    sym "="
    after <- line
    case after == eqLine of
        True  -> lineExpression
        False -> recordBelow

recordBelow :: Parser S.Expr
recordBelow = do
    pos <- here
    S.Form pos <$> block recordLine

recordLine :: Parser S.Expr
recordLine = choice
    [ pair
    , included ]


-- An expression on a line of its own: it may go on as a case, its branches below it, or end
-- in a where
lineExpression :: Parser S.Expr
lineExpression = do
    pos <- here
    subject  <- expression
    branches <- many branch
    let e = case branches of
                [] -> subject
                bs -> S.Form pos (S.Symbol pos "case" : subject : bs)
    whereClause e

-- e where a = 1 …: the bindings, then e, as the Lisp's let
whereClause :: S.Expr -> Parser S.Expr
whereClause e = do
    clause <- optional $ do
        pos <- here
        whereKeyword
        -- One or more bindings a line, each ended where the next name = begins; the lines aligned
        bindings <- block (some binding)
        pure (pos, concat (concat bindings))
    pure $ case clause of
        Nothing            -> e
        Just (pos, pairs') -> S.Form pos [S.Symbol pos "let", S.Form pos pairs', e]
    where
    binding = do
        (pos, name) <- valueName
        value <- valueOf
        pure [S.Form pos [S.Symbol pos "%binder", S.Literal pos (S.Str name)], value]

    -- A where closes the expression at whose column it stands, so it alone may stand there,
    -- as well as right of it
    whereKeyword = do
        ref <- asks refCol
        c <- column
        guard (c >= ref)
        void (lift (try (string "where" <* notFollowedBy (satisfy identChar)) <* sc))

-- | head = result
branch :: Parser S.Expr
branch = do
    pos <- here
    sym "|"
    h <- caseHead
    sym "="
    result <- expression
    pure (S.Form pos [h, result])

caseHead :: Parser S.Expr
caseHead = choice
    [ do pos <- here; keyword "otherwise"; pure (S.Symbol pos "otherwise")
    , arrayPattern
    , binderHole
    , typeExpr ]

arrayPattern :: Parser S.Expr
arrayPattern = do
    pos <- here
    sym "["
    holes <- binderHole `sepBy` sym "|"
    sym "]"
    pure (S.Form pos holes)

binderHole :: Parser S.Expr
binderHole = do
    pos <- here
    hole <- token' . try $ do
        _    <- char '?'
        dots <- optional (string "..")
        name <- lowerPart
        pure (maybe "?" (const "?..") dots <> internal name)
    pure (S.Hole pos hole)


-- Expressions, loosest first

expression :: Parser S.Expr
expression = lambda <|> asserted

-- fn x y => e
lambda :: Parser S.Expr
lambda = do
    pos <- here
    keyword "fn"
    params <- some valueName
    sym "=>"
    body <- expression
    pure (S.Form pos [S.Symbol pos "fn", S.Form pos [ S.Symbol p n | (p, n) <- params ], body])

-- e :: T
asserted :: Parser S.Expr
asserted = do
    pos <- here
    e <- piped
    offset <- lift getOffset
    written <- optional (sym "::" *> typeExpr)
    case (written, e) of
        (Nothing, _) -> pure e
        -- empty :: T: the empty value of T's kind, made so, and T asserted of it where T says more
        -- than its kind, Record k -> P failing for the key it lacks
        (Just t, S.Symbol _ mark) | mark == emptyMark
            -> case emptyOf t of
                   Nothing                       -> lift (refuseAt offset EmptyTagUnread)
                   Just made | plainKind t       -> pure made
                             | otherwise         -> pure (S.Form pos [S.Symbol pos "%infix", made, S.Symbol pos "assert", t])
        (Just t, _)  -> pure (S.Form pos [S.Symbol pos "%infix", e, S.Symbol pos "assert", t])
    where
    plainKind = \case
        S.Symbol _ kind -> kind `elem` ["record", "array"]
        _more           -> False

-- The mark empty is read as until a written type gives its kind; it cannot be written
emptyMark :: Text
emptyMark = "%empty"

-- The empty value a written type makes: the empty record for a record type, the empty array for
-- an array type, as the Lisp's (make record) and (make array); a type that is plainly neither,
-- or a refinement, whose kind is the lattice's to say, is not read yet
emptyOf :: S.Expr -> Maybe S.Expr
emptyOf = \case
    S.Symbol pos "record"                    -> Just (made pos "record")
    S.Form pos (S.Symbol _ "record" : _ : _) -> Just (made pos "record")
    S.Symbol pos "array"                     -> Just (made pos "array")
    S.Form pos [S.Symbol _ "array", _]       -> Just (made pos "array")
    _notPlainly                              -> Nothing
    where
    made pos kind = S.Form pos [S.Symbol pos "make", S.Symbol pos kind]

-- e |> f a |> g, and e with k = v with l = w: each a step of one threading, as the Lisp's ->
piped :: Parser S.Expr
piped = do
    pos <- here
    first <- operation
    steps <- many step
    pure $ case (steps, first) of
        ([], _)            -> first
        (withs, _) | all isWith withs
                           -> S.Form pos (S.Symbol pos "with" : first : concatMap withPairs withs)
        _mixed             -> S.Form pos (S.Symbol pos "->" : first : map stepForm steps)
    where
    step = choice
        [ do sym "|>"; Left <$> application
        -- with, then a key: a with followed by = is itself a key, the next pair's, so the step is
        -- taken back
        , do pos <- here
             (kPos, k) <- try (keyword "with" *> key)
             sym "="
             v <- operation
             pure (Right (pos, S.Form kPos [S.Symbol kPos "%attr", S.Literal kPos (S.Str k), v])) ]

    isWith = either (const False) (const True)
    withPairs = either (const []) (pure . snd)

    -- A step of a threading: a call written without its first argument, or a with
    stepForm = \case
        Left (S.Form p xs)       -> S.Form p xs
        Left f                   -> S.Form (S.exprPos f) [f]
        Right (p, attr)          -> S.Form p [S.Symbol p "with", attr]

-- Operands joined by operators, grouped by the partial order (see 'order'): two operators side by
-- side group as the order says, and with no order between them the parser stops. ∈ takes a type.
operation :: Parser S.Expr
operation = do
    first <- application
    rest  <- many $ try $ do
        offset <- lift getOffset
        pos <- here
        (written, name) <- operatorSign
        -- A '>' with nothing after it closes a set-builder, so the sign is taken back
        operand <- case name of
                       "in" -> typeExpr
                       _    -> application
        pure (Op offset pos written name, operand)
    grouped first rest

-- An operator as written, and its name in the compiler's spelling
data Op = Op
    { opOffset  :: Int
    , opPos     :: SourcePos
    , opWritten :: Text
    , opName    :: Text
    }

operatorSign :: Parser (Text, Text)
operatorSign = choice
    [ ("or", "or")   <$ keyword "or"
    , ("and", "and") <$ keyword "and"
    , ("∈", "in")    <$ (sym "∈" <|> keyword "in")
    , choice [ (written, name) <$ sym written | (written, name) <- signs ] ]
    where
    signs = [ ("==", "eq"), ("!=", "neq"), ("<=", "leq"), (">=", "geq"), ("<", "lt"), (">", "gt")
            , ("++", "++"), ("+", "+"), ("-", "-"), ("*", "*"), ("/", "/") ]

-- The families of operators, which the order relates
data Family = Times | Plus | Join | Compare | And | Or
    deriving (Eq)

familyOf :: Text -> Family
familyOf = \case
    "*"   -> Times
    "/"   -> Times
    "+"   -> Plus
    "-"   -> Plus
    "++"  -> Join
    "and" -> And
    "or"  -> Or
    _     -> Compare

-- Whether one family binds tighter than another: * and / over + and -; both, and ++, over the
-- comparisons; every one of them over and, and over or. ++ and the arithmetic are unrelated.
tighter :: Family -> Family -> Bool
tighter a b = (a, b) `elem` pairs
    where
    pairs = [ (Times, Plus), (Times, Compare), (Plus, Compare), (Join, Compare) ]
         <> [ (x, And) | x <- [Times, Plus, Join, Compare] ]
         <> [ (x, Or)  | x <- [Times, Plus, Join, Compare, And] ]

-- What the operator on the stack does when the next arrives: applies first, waits, or meets one
-- it has no order with
data Step = Reduce | Shift | Refuse

order :: Op -> Op -> Step
order left right =
    let (a, b) = (familyOf (opName left), familyOf (opName right))
    in case (a == b, tighter a b, tighter b a) of
           (True, _, _) -> case a of
                               Compare -> Refuse                 -- no comparison chains
                               And     -> Shift                  -- right to left
                               Or      -> Shift
                               _       -> Reduce                 -- left to right
           (_, True, _) -> Reduce
           (_, _, True) -> Shift
           _neither     -> Refuse

-- The operands and operators, grouped by the order, by a stack: as the shunting-yard does it,
-- each operator compared with the one before it, never chosen between where they are unrelated
grouped :: S.Expr -> [(Op, S.Expr)] -> Parser S.Expr
grouped first rest = go [first] [] rest
    where
    go operands ops = \case
        [] -> pure (finish operands ops)
        (op, operand) : more
            -> case ops of
                   waiting : _ -> case order waiting op of
                                      Reduce -> go (reduce operands waiting) (drop 1 ops) ((op, operand) : more)
                                      Shift  -> go (operand : operands) (op : ops) more
                                      Refuse -> lift (refuseAt (opOffset op) (Unrelated (opWritten waiting) (opWritten op)))
                   []          -> go (operand : operands) [op] more

    finish operands = \case
        []            -> head' operands
        waiting : ops -> finish (reduce operands waiting) ops

    reduce (b : a : operands) op = applied op a b : operands
    reduce operands _            = operands

    head' (e : _) = e
    head' []      = first

    -- The forms the Lisp writes: arithmetic, ++, and and or prefix; a comparison or ∈ infix
    applied op a b = case familyOf (opName op) of
        Compare -> S.Form (opPos op) [S.Symbol (opPos op) "%infix", a, S.Symbol (opPos op) (opName op), b]
        _       -> S.Form (opPos op) [S.Symbol (opPos op) (opName op), a, b]

-- A problem raised where it is, not where the parser has got to
refuseAt :: Int -> Layout -> Parsec Layout Text a
refuseAt offset problem = parseError (FancyError offset (Set.singleton (ErrorCustom problem)))

-- Application by juxtaposition; a record's lines below, deeper, as the last argument of a
-- function's name standing alone at its line's end
application :: Parser S.Expr
application = do
    pos <- here
    headLine <- line
    headOffset <- lift getOffset
    f <- atom
    -- 'key =' always begins an item, never an argument: = is an item marker
    args <- many (notFollowedBy (try (key >> sym "=")) *> atom)
    -- A literal is never applied: the parser stops rather than read it as elements or a call
    when (isLiteral f && not (null args)) (lift (refuseAt headOffset LiteralApplied))
    nextLine <- line
    let alone = null args && nextLine > headLine && isName f
    blockArgument <- case alone of
                         True  -> optional recordBelowDeeper
                         False -> pure Nothing
    pure $ case args <> maybe [] pure blockArgument of
        []  -> f
        all' -> S.Form pos (f : all')
    where
    isName = \case
        S.Symbol _ _ -> True
        _notAName    -> False

    isLiteral = \case
        S.Literal _ _ -> True
        _notOne       -> False

    recordBelowDeeper = do
        ref <- asks refCol
        c <- column
        guard (c > ref)
        local (\o -> o { itemStart = -1 }) recordBelow

atom :: Parser S.Expr
atom = choice
    -- empty, its kind not yet given: a written type gives it (see 'emptyOf'), or it is refused
    [ do pos <- here; S.Symbol pos emptyMark <$ keyword "empty"
    , do pos <- here; S.Literal pos . S.Str <$> stringLiteral
    , do pos <- here; S.Literal pos . S.Num <$> number
    , do pos <- here; S.Literal pos (S.Bool True)  <$ keyword "true"
    , do pos <- here; S.Literal pos (S.Bool False) <$ keyword "false"
    , do pos <- here; S.Literal pos . S.Str <$> prose
    , array
    , inlineRecord
    -- ( e ), or ( e where a = 1  b = 2 ): a where after any expression
    , try (sym "(" *> (expression >>= whereClause) <* sym ")")
    , uncurry S.Symbol <$> valueName ]

-- ( k = v  l = w ): a record on one line, its pairs ended where the next key = begins, an include
-- first if it has one
inlineRecord :: Parser S.Expr
inlineRecord = do
    pos <- here
    _ <- try (sym "(" <* lookAhead (try (key >> sym "=") <|> keyword "include"))
    items <- some (inlinePair <|> included)
    sym ")"
    pure (S.Form pos items)
    where
    inlinePair = do
        (kPos, k) <- try (key <* lookAhead (sym "="))
        sym "="
        value <- expression
        pure (S.Form kPos [S.Symbol kPos "%attr", S.Literal kPos (S.Str k), value])

-- prose | text, each later line's bar in the first's column, folded as the Lisp's prose is
prose :: Parser Text
prose = do
    keyword "prose"
    c <- column
    _ <- token' (char '|')
    first <- lift (takeWhileP Nothing (/= '\n'))
    rest <- lift (many (try (do
                        void (char '\n')
                        void (takeWhileP Nothing (== ' '))
                        c' <- sourceColumn <$> getSourcePos
                        guard (c' == c)
                        void (char '|')
                        takeWhileP Nothing (/= '\n'))))
    lift sc
    pure (foldProse (first : rest))

-- [ a | b ], or elements down the page between ---: the Lisp's (make array a b). An element of
-- pairs is one record.
array :: Parser S.Expr
array = do
    pos <- here
    sym "["
    elements <- concat <$> (element `sepBy` (sym "---" <|> sym "|"))
    sym "]"
    pure (S.Form pos (S.Symbol pos "make" : S.Symbol pos "array" : elements))
    where
    element = literalRun <|> (pure <$> recordElement) <|> (pure <$> expression)

    -- Literals side by side, and nothing else up to the next separator: each an element, a
    -- literal never being applied
    literalRun = try $ do
        literals <- some literalAtom
        guard (length literals >= 2)
        _ <- lookAhead (sym "|" <|> sym "---" <|> sym "]")
        pure literals
    literalAtom = choice
        [ do p <- here; S.Literal p . S.Str <$> stringLiteral
        , do p <- here; S.Literal p . S.Num <$> number
        , do p <- here; S.Literal p (S.Bool True)  <$ keyword "true"
        , do p <- here; S.Literal p (S.Bool False) <$ keyword "false" ]
    -- A record's lines, begun by a pair or an include
    recordElement = do
        pos <- here
        _ <- try (lookAhead (try (key >> sym "=") <|> keyword "include"))
        S.Form pos <$> block recordLine


-- Types, written as the Lisp writes them, for S.readType

typeExpr :: Parser S.Expr
typeExpr = do
    pos <- here
    first <- meet
    rest <- many (sym "∪" *> meet)
    pure (foldl (\a b -> S.Form pos [S.Symbol pos "union", a, b]) first rest)

meet :: Parser S.Expr
meet = do
    pos <- here
    first <- appliedType
    choice
        [ do sym "∖"; b <- appliedType; pure (S.Form pos [S.Symbol pos "setminus", first, b])
        , do rest <- many (sym "∩" *> appliedType)
             pure (foldl (\a b -> S.Form pos [S.Symbol pos "intersect", a, b]) first rest) ]

-- Array P, Gt 1600, Vector P n: a type applied to its arguments
appliedType :: Parser S.Expr
appliedType = do
    pos <- here
    f <- typeAtom
    args <- many typeArgument
    pure $ case args of
        [] -> f
        _  -> S.Form pos (f : args)
    where
    -- 'key ->' begins a record type's next maplet, and 'key =' a record's next pair, never an argument
    typeArgument = notFollowedBy (try (key >> (sym "->" <|> sym "="))) *> choice
        [ uncurry S.Symbol <$> typeName
        , do p <- here; S.Literal p . S.Str <$> stringLiteral
        , do p <- here; S.Literal p . S.Num <$> number
        , uncurry S.Symbol <$> valueName
        , try (sym "(" *> typeExpr <* sym ")") ]

typeAtom :: Parser S.Expr
typeAtom = choice
    [ recordType
    , uncurry S.Symbol <$> typeName
    , do p <- here; S.Literal p . S.Str <$> stringLiteral
    , do p <- here; S.Literal p . S.Num <$> number
    , binderHole
    , typedBinder
    , try (sym "(" *> typeExpr <* sym ")") ]

-- Record, then its maplets, key -> Type, one a line and aligned, and .. last if it is open:
-- the Lisp's (record <k ↦ p> …). Record alone is every record. Until the switch's changes of
-- meaning, every record type is open, as the Lisp's is, and .. changes nothing.
recordType :: Parser S.Expr
recordType = do
    pos <- here
    _ <- token' (try (string "Record" <* notFollowedBy (satisfy (\c -> isAlphaNum c || c == '-'))))
    -- One or more maplets a line, each ended where the next key -> begins; the lines aligned
    maplets <- concat <$> option [] (block (some (maplet <|> openEnd)))
    pure $ case [ m | Just m <- maplets ] of
        []       -> S.Symbol pos "record"
        written  -> S.Form pos (S.Symbol pos "record" : written)
    where
    maplet = do
        (pos, k) <- try (key <* lookAhead (sym "->"))
        sym "->"
        ty <- typeExpr
        pure (Just (S.Form pos [S.Symbol pos "at", S.Symbol pos k, ty]))
    openEnd = Nothing <$ sym ".."

-- (?n : T): a value of T, named n where the type is checked
typedBinder :: Parser S.Expr
typedBinder = try $ do
    pos <- here
    sym "("
    hole <- binderHole
    sym ":"
    ty <- typeExpr
    sym ")"
    pure (S.Form pos [S.Symbol pos "assert", hole, ty])
