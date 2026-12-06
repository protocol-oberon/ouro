
module Data.Ouro.Lisp.Lexer where

import           Data.Char                  (isLetter, isSpace)
import qualified Data.IntSet                as IntSet
import           Data.Functor               (void)
import qualified Data.List.NonEmpty         as NE
import           Data.Ouro.Error.Types      (ErrorContext (..), OuroError (..),
                                             SyntaxError (..))
import qualified Data.Ouro.Lisp.Tokens      as Tkn
import           Data.Text                  (Text)
import qualified Data.Text                  as T
import           Data.Void                  (Void)
import qualified Text.Megaparsec            as M
import           Text.Megaparsec            (MonadParsec (eof, lookAhead, notFollowedBy, takeWhileP),
                                             ParseError (..), Parsec, choice,
                                             getSourcePos, many,
                                             oneOf, option, optional, runParser,
                                             some, try, (<|>))
import           Text.Megaparsec.Char       (alphaNumChar, char, eol, hspace,
                                             letterChar, space1, spaceChar,
                                             string)
import qualified Text.Megaparsec.Char.Lexer as L
import           Text.Megaparsec.Error      (ErrorItem (Tokens),
                                             ParseErrorBundle)



type Parser = Parsec Void Text

sc :: Parser ()
sc = L.space
    space1                         -- Consume standard whitespace
    (L.skipLineComment ";")       -- Line comments start with ;;
    (L.skipBlockComment "#|" "|#") -- Optional: standard block comment syntax


-- Seals the structural starting coordinates right when the token matching begins
withPos :: Parser Tkn.TokenType -> Parser Tkn.Token
withPos p = do
            pos       <- getSourcePos
            tokenType <- p
            pure $ Tkn.Token pos tokenType


-- Lexeme wrapper ensuring spaces are skipped post-token
lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc


-- Rigid Structural Syntax Elements. Ouro has no brackets: '[' and ']' are errors where they
-- are written, which say how an array is written. '<' and '>' delimit an infix expression,
-- <a op b>, its '<' written against the first operand and its '>' against the last. So a '<'
-- with a space or a ')' after it is lt, and a '>' with a space or a '(' before it and a space
-- or a ')' after it is gt: <x < 3>, (> 1600). Whether a '>' follows a space is read off the
-- input before lexing, the offsets given. '<=' and '>=' are ≤ and ≥'s old names.
pDelims :: IntSet.IntSet -> Parser Tkn.Token
pDelims gtAt = lexeme . withPos $ choice
                             [ Tkn.OpenParen    <$ char '('
                             , Tkn.CloseParen   <$ char ')'
                             , Tkn.DotDot       <$ string ".."
                             , noBrackets
                             , oldComparison
                             , try (Tkn.Symbol "lt" <$ char '<' <* lookAhead apart)
                             , try (do offset <- M.getOffset
                                       _      <- char '>'
                                       case IntSet.member offset gtAt of
                                           True  -> Tkn.Symbol "gt" <$ lookAhead apart
                                           False -> fail "a '>' closing infix")
                             , Tkn.OpenAngle    <$ char '<'
                             , Tkn.CloseAngle   <$ char '>'
                             ]
    where
    -- What follows a comparison: a space, a ')' or the end
    apart = () <$ spaceChar <|> () <$ char ')' <|> eof

    noBrackets :: Parser Tkn.TokenType
    noBrackets = do
                 startOffset <- M.getOffset
                 _           <- oneOf ("[]" :: String)
                 M.region (\err -> M.setErrorOffset startOffset err)
                          (fail "Ouro has no brackets: an array is written in parentheses, (1 2 3)")

    oldComparison :: Parser Tkn.TokenType
    oldComparison = do
                    startOffset <- M.getOffset
                    written     <- try (choice (map string ["<=", ">="]) <* lookAhead apart)
                    M.region (\err -> M.setErrorOffset startOffset err) (fail (T.unpack (renamed written)))

    renamed written = "'" <> written <> "' is now '" <> symbol written <> "': ("
                   <> symbol written <> " a b), or (" <> word written <> " a b)"

    symbol, word :: Text -> Text
    symbol = \case
        "<=" -> "≤"
        _geq -> "≥"
    word = \case
        "<=" -> "leq"
        _geq -> "geq"


-- Core Operational Keywords & Symbols. A keyword that only begins a longer name
-- ('documents', 'important') backtracks, so the name is read as a symbol. A definition is
-- define with the kind it defines, each tried on its own, since each begins with define.
pCoreKeywords :: Parser Tkn.Token
pCoreKeywords = lexeme . withPos . try $ choice
    [ Tkn.Import   <$ string "import"   <* endOfWord
    , Tkn.Export   <$ string "export"   <* endOfWord
    , try (Tkn.DefineProcedure  <$ string "define/procedure"  <* endOfWord)
    , try (Tkn.DefineRefinement <$ string "define/refinement" <* endOfWord)
    , try (Tkn.DefineConstant   <$ string "define/constant"   <* endOfWord)
    , try (Tkn.Document <$ string "document" <* endOfWord)
    , Tkn.RetiredGraph <$ string "graph" <* endOfWord
    ]

    where
    endOfWord = choice [space1, () <$ lookAhead (oneOf ("()" :: String)), eof]


-- A definition says what it defines: define/procedure, define/refinement or define/constant.
-- define on its own, or with another kind, is an error where it is written, as are defn,
-- defn/const and defn/property, which the define forms replace. Any other name that begins
-- with either ('defined', 'defnode', 'defn/constant') is a name.
pDefinitionWords :: Parser Tkn.Token
pDefinitionWords = lexeme . withPos $ do
    startOffset <- M.getOffset
    written     <- try $ do
                   word    <- choice [string "define", string "defn"] <* (() <$ lookAhead (char '/') <|> notFollowedBy symbolChar)
                   variant <- T.pack <$> many symbolChar
                   case (word, variant) of
                       ("defn", other) | other `notElem` ["", "/const", "/property"]
                           -> fail "a name"
                       _definition
                           -> pure (word <> variant)
    M.region (\err -> M.setErrorOffset startOffset err)
             (fail (T.unpack (retired written)))

    where
    retired :: Text -> Text
    retired = \case
        "defn"          -> "defn is now define/procedure: (define/procedure name (args) body)"
        "defn/const"    -> "defn/const is now define/constant: (define/constant name value)"
        "defn/property" -> "defn/property is now define/refinement: (define/refinement name (<x ⊢ record>) body)"
        written         -> "'" <> written <> "' is not a definition: say what is defined, with define/procedure, define/refinement or define/constant"


-- Attribute keys, ':key'. A key may start with '@', so JSON-LD's keywords can be written as
-- keys, as a local context's are: (:@vocab "https://example.org/"). After its first character
-- a key may hold ':', so a compact IRI is one key: :crm:P2_has_type.
pAttributes :: Parser Tkn.Token
pAttributes = lexeme . withPos $ do
                                 _       <- char ':'
                                 keyword <- option "" (string "@")
                                 first   <- keyChar
                                 rest    <- many (keyChar <|> char ':')
                                 pure (Tkn.Attr (keyword <> T.pack (first : rest)))
    where
    keyChar = alphaNumChar <|> oneOf ("-_" :: String)


-- Bar lines, '| …': a bar followed by a space, or alone at the end of its line, begins a line of text,
-- raw to the end of the line: ';' is no comment, '"' no string, '(' no form, and '\' escapes nothing.
-- A following line whose first character, after its indentation, is such a bar continues it,
-- and all are one token, a line each, with the bar, the space after it and trailing spaces dropped. '|-',
-- the ASCII spelling of ⊢, is not one: its bar is followed by neither.
pBarLines :: Parser Tkn.Token
pBarLines = lexeme . withPos
    $ do
      first <- try bar *> rest
      more  <- many (try (eol *> hspace *> bar) *> rest)
      pure (Tkn.ProseLines (first : more))

    where
    -- A bar that begins a bar line: followed by a space, the end of its line, or the file's end
    bar = char '|' <* lookAhead (void (char ' ') <|> void eol <|> eof)

    -- The rest of the line, after the one space that may follow the bar, its trailing spaces dropped
    rest = do
           _    <- optional (char ' ')
           text <- takeWhileP Nothing (\c -> c /= '\n' && c /= '\r')
           pure (T.stripEnd text)


-- The old hash forms, read until the cleanup that ends 0.7.0 makes them errors: the two old
-- empty values, and any other name that begins with a letter after the hash mark as a
-- refinement in its old spelling, built-in or defined in Ouro, titled, or imported,
-- people/titled. Its name is resolved as a binder's is.
pRetired :: Parser Tkn.Token
pRetired = lexeme . withPos $ do
                                 -- Grab the absolute stream offset BEFORE we consume any characters
                                 startOffset <- M.getOffset

                                 _      <- try (char '#')
                                 afterHash <- some symbolChar
                                 case afterHash of
                                     "record-empty" -> pure Tkn.RetiredEmptyRecord
                                     "array-empty"  -> pure Tkn.RetiredEmptyArray
                                     name@(first : _)
                                         | isLetter first
                                                    -> pure (Tkn.RetiredRefinement (T.pack name))
                                     other          -> M.region (\err -> M.setErrorOffset startOffset err)
                                                             (fail ("Unknown refinement: #" ++ other))

-- Structural Holes for Pattern Matching (? or ?name)
pHole :: Parser Tkn.Token
pHole = lexeme . withPos $ do
                           _    <- char '?'

                           -- Look for exactly two dots for the variadic capture
                           dots <- optional (char '.' >> char '.')

                           -- No '<' or '>', so a hole ends where an infix form closes: <k ↦ ?v>
                           rest <- many (alphaNumChar <|> oneOf ("_-+*/=!?&|~'" :: String))

                           -- Reconstruct the string based on whether the dots were found
                           let prefix = case dots of
                                            Just _  -> "?.."
                                            Nothing -> "?"

                           pure (Tkn.Hole (T.pack (prefix ++ rest)))

-- Standard Data Literals (Strings, Numbers, Bools). A word literal that only begins a longer
-- name ('truer') backtracks, so the name is read as a symbol. Ouro has no null: the word is an
-- error where it is written, and a name that only begins with it ('null-result') is a name.
pLiterals :: Parser Tkn.Token
pLiterals = lexeme . withPos $ choice
                               [ pString
                               , try pNumber
                               , try (pBoolean <* endOfName)
                               , noNull
                               ]

   where
   noNull :: Parser Tkn.TokenType
   noNull = do
            startOffset <- M.getOffset
            _           <- try (string "null" <* endOfName)
            M.region (\err -> M.setErrorOffset startOffset err)
                     (fail "Ouro has no null: leave the attribute out, or state why the value is absent")

   -- A string ends at its closing quote; one the input ends inside is reported where it
   -- opens, which is where the missing quote's partner is (gap 23)
   pString :: Parser Tkn.TokenType
   pString = do
             startOffset <- M.getOffset
             _   <- char '"'
             txt <- untilClosed startOffset
             pure (Tkn.String (T.pack txt))

   -- The next character is looked at, rather than the closing quote tried as an alternative:
   -- Megaparsec merges an alternative's error into the next one's, keeping the error furthest
   -- into the input, which would be the quote's, at the end, not the string's, where it opens
   untilClosed :: Int -> Parser String
   untilClosed startOffset = M.atEnd >>= \case
       True  -> M.region (\err -> M.setErrorOffset startOffset err)
                         (fail "This string is never closed: the file ends before its closing '\"'")
       False -> lookAhead M.anySingle >>= \case
           '"' -> [] <$ M.anySingle
           _   -> (:) <$> L.charLiteral <*> untilClosed startOffset

   pNumber :: Parser Tkn.TokenType
   pNumber = do
             -- We use pure () to strictly enforce no spaces between '-' and the digits
             let signHandler = L.signed (pure ())

             -- A whole number is read as an Integer, which no literal overflows, then made a Double
             num <- signHandler ((try L.float) <|> (fromIntegral <$> (L.decimal :: Parser Integer)))
             pure (Tkn.Number num)

   pBoolean :: Parser Tkn.TokenType
   pBoolean = choice
              [ Tkn.Boolean True  <$ string "true"
              , Tkn.Boolean False <$ string "false"
              ]

   endOfName :: Parser ()
   endOfName = notFollowedBy symbolChar



-- Fallback General Symbols (Variables, functions, operations)
pSymbol :: Parser Tkn.Token
pSymbol = lexeme . withPos $ Tkn.Symbol <$> symbolName


-- '->', a name of its own now '>' ends a name, with a variant after a '/', as ->/or. Written
-- against a name, ->x, it is an error, which would otherwise fall apart into '-' and a '>'.
pArrow :: Parser Tkn.Token
pArrow = lexeme . withPos $ do
    startOffset <- M.getOffset
    _           <- try (string "->")
    variant     <- option "" (T.cons '/' . T.pack <$> (char '/' *> some letterChar))
    next        <- optional (lookAhead symbolChar)
    case next of
        Nothing -> pure (Tkn.Symbol ("->" <> variant))
        Just _  -> M.region (\err -> M.setErrorOffset startOffset err)
                            (fail "'->' is written apart from what follows it: (-> x f)")


-- '|->', the ASCII spelling of ↦, read as at, as ↦ is. It is a token of its own, read before a
-- symbol can stop at its '>' and the '>' close an infix form, as '->' is; glued to a name,
-- |->x, it is an error.
pMapsTo :: Parser Tkn.Token
pMapsTo = lexeme . withPos $ do
    startOffset <- M.getOffset
    _           <- try (string "|->")
    next        <- optional (lookAhead symbolChar)
    case next of
        Nothing -> pure (Tkn.Symbol "at")
        Just _  -> M.region (\err -> M.setErrorOffset startOffset err)
                            (fail "'|->' is written apart from what follows it: <k |-> p>")


-- Private bindings in a let, written '$name value'. The name is any symbol, so the
-- binding can be referred to by that symbol.
pBinding :: Parser Tkn.Token
pBinding = lexeme . withPos $ Tkn.Binding <$> (char '$' *> symbolName)


-- The characters of a symbol. 'λ' on its own is read as 'fn', so it is fn everywhere: as
-- the head of a function, and as a name that cannot be used for anything else. A longer
-- name that begins with it, such as 'λx', is an ordinary symbol. The symbols of logic and
-- of sets are read the same way, as the names they stand for, so messages use the names. After
-- its first character a symbol may hold ':', so a path can name a compact IRI key: (get r crm:P2).
symbolName :: Parser Text
symbolName = do
             first <- letterChar <|> oneOf ("_+-*/=!&|~" :: String) <|> oneOf mathSymbols
             rest  <- many symbolChar
             pure $ case first : rest of
                        "λ"   -> "fn"
                        "¬"   -> "not"
                        "∧"   -> "and"
                        "∨"   -> "or"
                        "⋀"   -> "all"
                        "⋁"   -> "any"
                        "∀"   -> "forall"
                        "∃"   -> "exists"
                        "∄"   -> "omits"
                        "∪"   -> "union"
                        "∩"   -> "intersect"
                        "∖"   -> "setminus"
                        "⊆"   -> "subset"
                        "⋃"   -> "unions"
                        "⋂"   -> "intersections"
                        "⊨"   -> "satisfies"
                        "⊢"   -> "assert"
                        "|-"  -> "assert"
                        "∈"   -> "in"
                        "↦"   -> "at"
                        "≤"   -> "leq"
                        "≥"   -> "geq"
                        "≠"   -> "neq"
                        name  -> T.pack name
    where
    -- They are not letters, so each is allowed to begin a symbol by name
    mathSymbols = "¬∧∨⋀⋁∀∃∄∪∩∖⊆⋃⋂⊨⊢∈↦≤≥≠" :: String


-- A character a symbol may hold after its first
symbolChar :: Parser Char
symbolChar = alphaNumChar <|> oneOf ("_-+*/=!?&|~':" :: String)


pSingleToken :: IntSet.IntSet -> Parser Tkn.Token
pSingleToken gtAt =  pDelims gtAt
            <|> pBarLines
            <|> pCoreKeywords
            <|> pDefinitionWords
            <|> pAttributes
            <|> pBinding
            <|> pRetired
            <|> pHole
            <|> pArrow
            <|> pMapsTo
            <|> pLiterals
            <|> pSymbol


-- Reads a source file's tokens, or its first lexical error as an OuroError at its position
tokenize :: String -> Text -> Either OuroError [Tkn.Token]
tokenize filename input =
    case runParser (sc *> many (pSingleToken gtAt) <* eof) filename input of
        Right tokens -> Right tokens
        Left bundle  -> Left (translateLexError bundle)

    where
    -- The offsets of each '>' with a space or a '(' before it, which can be gt and not close infix
    gtAt = IntSet.fromList [ i | (i, before, c) <- zip3 [1 ..] (T.unpack input) (drop 1 (T.unpack input))
                               , c == '>', isSpace before || before == '(' ]

    translateLexError :: ParseErrorBundle T.Text Void -> OuroError
    translateLexError bundle =
        let -- Extract the primary parsing error sequence
            firstErr NE.:| _ = M.bundleErrors bundle

            -- Traverse the bundle states to compute the exact SourcePos where the error hit.
            ((_, pos) NE.:| _, _) = M.attachSourcePos M.errorOffset (M.bundleErrors bundle) (M.bundlePosState bundle)

            -- Extract the exact un-lexable context or custom failure reason
            context = case firstErr of
                          -- A 'fail' of the lexer's own, such as a never-closed string: its message
                          FancyError _ fancySet ->
                              case foldr (\x _ -> Just x) Nothing fancySet of
                                  Just (M.ErrorFail msg) -> Syntax LexicalError { rawLexeme = T.pack msg }
                                  _                      -> Syntax LexicalError { rawLexeme = "Malformed lexical sequence." }

                          -- Matches unexpected literal tokens/characters caught automatically by Megaparsec
                          TrivialError _ (Just (Tokens unexpectedChars)) _
                              -> Syntax LexicalError { rawLexeme = "Unexpected token: '" <> T.pack (NE.toList unexpectedChars) <> "'" }

                          TrivialError _ _ _
                              -> Syntax LexicalError { rawLexeme = "Malformed or unrecognized lexical token sequence." }

        in OuroError pos context
