{-|
Description : Names and literals spelt as Ouro writes them, for the printer and every message
Stability   : internal
-}
-- Names and literals as ML Ouro spells them, for the printer and for every message, so the two
-- never spell one apart. The compiler keeps the Lisp's names inside until the cleanup, a value's
-- kebab-case and a type's lowercase, the ML parser translating as it reads; 'valueName' and
-- 'typeName' translate back, and go when names are kept as ML writes them.
module Language.Ouroboros.Internal.Core.Names
( valueName
, typeName
, isOperatorName
, operatorValue
, operatorSign
, numberText
, quoted
) where

import           Data.Char (isControl, isUpper, ord, toUpper)
import           Data.Text (Text)
import qualified Data.Text as T
import           Numeric   (showFFloat, showHex)


-- A value's name: kebab-case as snake_case, to-string as to_string, its qualifier too; an
-- operator in parentheses, (+), number/(-)
valueName :: Text -> Text
valueName name = case isOperatorName name of
    True  -> operatorValue name
    False -> snake name

-- A type's name in Big-Kebab-case after its qualifier, each part capitalised: text is Text,
-- aat-term Aat-Term, base/aat-term base/Aat-Term
typeName :: Text -> Text
typeName name =
    let (qualifier, written) = T.breakOnEnd "/" name
    in snake qualifier <> T.intercalate "-" (map capitalised (T.splitOn "-" written))
    where
    capitalised w = case T.uncons w of
        Just (c, cs) | not (isUpper c) -> T.cons (toUpper c) cs
        _otherwise                     -> w

snake :: Text -> Text
snake = T.map (\c -> case c of '-' -> '_'; other -> other)


-- A name that is an operator: no letter in what follows its qualifier, + or number//
isOperatorName :: Text -> Bool
isOperatorName name =
    let (_, rest) = qualified name
    in not (T.null rest) && not (T.any (\c -> isWordChar c && c /= '-') rest)

-- An operator as a value: its sign in parentheses, after its qualifier, number/(-); spaced inside
-- where it begins with *, ( * ), (* opening a comment
operatorValue :: Text -> Text
operatorValue name =
    let (qualifier, op) = qualified name
        sign            = operatorSign op
        inner           = case T.isPrefixOf "*" sign of
                              True  -> " " <> sign <> " "
                              False -> sign
    in snake qualifier <> "(" <> inner <> ")"

-- An operator as ML writes it: the comparisons by their signs, any other as it is
operatorSign :: Text -> Text
operatorSign = \case
    "eq"  -> "=="
    "neq" -> "!="
    "lt"  -> "<"
    "leq" -> "<="
    "gt"  -> ">"
    "geq" -> ">="
    "in"  -> "∈"
    other -> other

-- A name's qualifier, its words each followed by /, and the rest: number//, number/ and /
qualified :: Text -> (Text, Text)
qualified name = case T.span isWordChar name of
    (word, after)
        | not (T.null word), Just rest <- T.stripPrefix "/" after, not (T.null rest)
            -> let (qualifier, op) = qualified rest in (word <> "/" <> qualifier, op)
    _unqualified
        -> ("", name)

isWordChar :: Char -> Bool
isWordChar c = c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("_-" :: String)


-- A number as written: a whole one without a point
numberText :: Double -> Text
numberText n
    | n == fromInteger (round n), abs n < 1e15 = T.pack (show (round n :: Integer))
    | otherwise                                = T.pack (showFFloat Nothing n "")

-- A text in quotes, its quotes, backslashes and breaks escaped
quoted :: Text -> Text
quoted s = "\"" <> T.concatMap escape s <> "\""
    where
    escape = \case
        '"'  -> "\\\""
        '\\' -> "\\\\"
        '\n' -> "\\n"
        '\t' -> "\\t"
        '\r' -> "\\r"
        -- any other control character, and the line and paragraph separators, by its code point
        c | isControl c || c `elem` ['\x2028', '\x2029']
             -> "\\u{" <> T.pack (map toUpper (showHex (ord c) "")) <> "}"
          | otherwise
             -> T.singleton c
