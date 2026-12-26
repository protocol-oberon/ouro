{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedStrings #-}

{-|
Description : JSON read into the JSON-LD tree, for @ouro validate@
Stability   : internal
-}
module Language.Ouroboros.Internal.Read.Json where

import           Control.Applicative                    (empty)
import           Data.Char                              (chr, digitToInt, ord)
import           Data.Scientific                        (toRealFloat)
import           Data.Text                              (Text, pack)
import           Data.Void                              (Void)
import           Language.Ouroboros.Internal.Base.Uri   (Uri, uriParser)
import           Language.Ouroboros.Internal.Core.Json  (Expr)
import qualified Language.Ouroboros.Internal.Core.Json  as Expr
import qualified Language.Ouroboros.Internal.Core.Kinds as JLD
import           Numeric                                (showHex)
import           Text.Megaparsec                        (ParseErrorBundle, Parsec, anySingle, between, choice, count,
                                                         manyTill, parse, sepBy, try, (<|>))
import           Text.Megaparsec.Char                   (char, hexDigitChar, space1, string)
import qualified Text.Megaparsec.Char.Lexer             as L



type Parser = Parsec Void Text

-- Space Consumer: handles whitespace
sc :: Parser ()
sc = L.space space1 empty empty


lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc


symbol :: Text -> Parser Text
symbol = L.symbol sc


-- Parse primitives (without pURI, since URI keys belong to Record scopes)
pExpr :: Parser (Expr 'JLD.Primitive)
pExpr = lexeme $  pRecord
              <|> pArray
              <|> pString
              <|> pNumber
              <|> pBoolean
              <|> pNull


-- A record: its attribute pairs in the order they were written. "@context" is an ordinary key,
-- its value read as any value is.
pRecord :: Parser (Expr 'JLD.Primitive)
pRecord = between (symbol "{") (symbol "}") $
    Expr.Record <$> pRecordField `sepBy` symbol ","

pRecordField :: Parser (Text, Expr 'JLD.Primitive)
pRecordField = choice
    [ try pURIAttr
    , pDateAttr
    , pAttr
    ]


pQuotedURI :: Parser Uri
pQuotedURI = between (char '"') (char '"') uriParser


-- Parse Array using the structural primitive wrapper
pArray :: Parser (Expr 'JLD.Primitive)
pArray = between (symbol "[") (symbol "]") $ do
    elems <- pExpr `sepBy` symbol ","
    return $ Expr.Array elems


-- An attribute pair, its key and its value
pAttr :: Parser (Text, Expr 'JLD.Primitive)
pAttr = do
    key <- pKey
    _   <- symbol ":"
    val <- pExpr
    pure (key, val)


-- The "id" attribute pair, whose value is a blank node or a URI
pURIAttr :: Parser (Text, Expr 'JLD.Primitive)
pURIAttr = do
           _   <- symbol "\"id\""
           _   <- symbol ":"
           val <- choice
                  [ try pBlankNodeCase
                  , pURICase
                  ]
           pure ("id", val)

           where
           pBlankNodeCase :: Parser (Expr 'JLD.Primitive)
           pBlankNodeCase = do
                            _   <- char '"'
                            _   <- string "_:"
                            str <- manyTill jsonChar (char '"')
                            pure . Expr.BlankNode . pack $ "_:" ++ str

           pURICase :: Parser (Expr 'JLD.Primitive)
           pURICase = Expr.URI <$> pQuotedURI


-- A TimeSpan's dates. Once a date's key and its colon are read, the value must be a date:
-- the parser does not go back to read the pair as an ordinary one (gap 54)
pDateAttr :: Parser (Text, Expr 'JLD.Primitive)
pDateAttr = do
            key <- try (choice [ dateKey k | k <- dateKeys ] <* symbol ":")
            _   <- char '"'
            str <- lexeme $ manyTill jsonChar (char '"')

            -- Attempt to parse the timestamp value strictly
            case Expr.parseDate str of
                Just utcTime -> pure (key, Expr.Date utcTime)
                -- Halts validation immediately and raises a localized parse error
                Nothing      -> fail $ "Invalid ISO 8601 Timestamp format for "
                                    ++ show key
                                    ++ ". Expected format: \"YYYY-MM-DDTHH:MM:SSZ\" but got: "
                                    ++ show str

            where
            dateKeys = ["begin_of_the_begin", "end_of_the_begin", "begin_of_the_end", "end_of_the_end"]

            -- The key in its quotes, as the key itself
            dateKey k = k <$ try (symbol ("\"" <> k <> "\""))



pString :: Parser (Expr 'JLD.Primitive)
pString = Expr.String . pack <$> (char '"' *> manyTill jsonChar (char '"'))


pNumber :: Parser (Expr 'JLD.Primitive)
pNumber = lexeme $ do
    num <- L.scientific
    return $ Expr.Number (toRealFloat num)


pBoolean :: Parser (Expr 'JLD.Primitive)
pBoolean =  (Expr.Boolean True  <$ symbol "true")
        <|> (Expr.Boolean False <$ symbol "false")


pNull :: Parser (Expr 'JLD.Primitive)
pNull = Expr.Null <$ symbol "null"


pKey :: Parser Text
pKey = lexeme $ do
                _   <- char '"'
                str <- manyTill jsonChar (char '"')
                return $ pack str


-- A character of a JSON string, as RFC 8259 reads one (gap 21): any character but a quote,
-- a backslash or a control character as it is, or an escape: \" \\ \/ \b \f \n \r \t, or
-- \u and four hex digits, a character outside the Basic Multilingual Plane being a pair of
-- them, a surrogate pair. Any other escape, such as Haskell's \x41, is an error.
jsonChar :: Parser Char
jsonChar = anySingle >>= \case
    '\\'          -> escape
    c | c < ' '   -> fail ("A control character in a JSON string is written escaped, as \\u" <> hex4 c)
      | otherwise -> pure c
    where
    escape = anySingle >>= \case
        '"'   -> pure '"'
        '\\'  -> pure '\\'
        '/'   -> pure '/'
        'b'   -> pure '\b'
        'f'   -> pure '\f'
        'n'   -> pure '\n'
        'r'   -> pure '\r'
        't'   -> pure '\t'
        'u'   -> codeUnit >>= unicode
        other -> fail ("'\\" <> [other] <> "' is not a JSON escape: JSON's are \\\" \\\\ \\/ \\b \\f \\n \\r \\t and \\u with four hex digits")

    -- A \u escape: a character, or the high half of a surrogate pair, whose low half follows
    unicode n
        | n >= 0xD800, n <= 0xDBFF = do
                                     _  <- try (string "\\u") <|> fail "A \\u escape of a high surrogate is followed by its low surrogate, \\uDC00 to \\uDFFF"
                                     lo <- codeUnit
                                     case lo >= 0xDC00 && lo <= 0xDFFF of
                                         True  -> pure (chr (0x10000 + (n - 0xD800) * 0x400 + (lo - 0xDC00)))
                                         False -> fail "A \\u escape of a high surrogate is followed by its low surrogate, \\uDC00 to \\uDFFF"
        | n >= 0xDC00, n <= 0xDFFF = fail "A low surrogate, \\uDC00 to \\uDFFF, follows a high one: alone it is not a character"
        | otherwise                = pure (chr n)

    codeUnit = foldl (\acc d -> acc * 16 + digitToInt d) 0 <$> count 4 hexDigitChar

    hex4 c = let h = showHex (ord c) "" in replicate (4 - length h) '0' <> h


go :: String -> Text -> Either (ParseErrorBundle Text Void) (Expr 'JLD.Primitive)
go = parse pExpr
