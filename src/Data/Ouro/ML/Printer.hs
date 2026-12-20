{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

-- The printer of ML Ouro: the surface tree written as ML Ouro, and a Lisp file converted by it.
-- Names are written in ML's spelling, the compiler's kebab-case as snake_case and a refinement's
-- name capitalised, the parser's translation run backwards; keys are data, written as they are.
--
-- What the ML parser reads back is the very tree printed, after Canon, but where the ML has one
-- spelling for what the Lisp writes two ways: a threading of withs, (-> r (with :a 1) (with :b
-- 2)), is written as one record, include r then its pairs, which means the same and is another
-- tree. A form the ML has no spelling for is written as a comment saying so, and counted.
module Data.Ouro.ML.Printer
( convertLisp
, Conversion (..)
, printDecl
) where

import           Control.Monad.State.Strict  (runStateT)
import           Data.List                   (intersperse)
import           Data.Maybe                  (isJust)
import           Data.Ouro.Error.Types       (OuroError)
import           Data.Ouro.Lisp.Analysis.Forms (BlockTarget (..), determineBlockTarget)
import qualified Data.Ouro.Lisp.Lexer        as LX
import           Data.Ouro.Lisp.Module.Types (Associativity (..), Fixity (..), HigherExpression (..), Import (..),
                                              SomeFunction (..))
import qualified Data.Ouro.Lisp.Module.Types as M
import           Data.Ouro.Lisp.Parser       (ParseState (..), collectHigherExpressions)
import           Data.Ouro.ML.Parser         (ParsedDecl (..), foldProse)
import           Data.Ouro.Lisp.Canon.Traverse (bottomUp)
import           Data.Ouro.ML.Fixity         (alike, builtinFixities, tighterIn)
import           Data.Ouro.ML.Spelling       (isOperatorName, numberText, operatorValue, quoted,
                                              typeName, valueName)
import qualified Data.Ouro.Lisp.Surface      as S
import qualified Data.Ouro.Lisp.Tokens       as Tkn
import qualified Data.Ouro.Refinement.Type   as R
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import           Text.Megaparsec             (SourcePos, sourceLine, unPos)
import qualified Text.Megaparsec.Pos         as MP


-- A file converted: its ML text, and each form the ML has no spelling for, by where it was
data Conversion = Conversion
    { convertedText :: Text
    , unconverted   :: [(SourcePos, Text)]
    } deriving (Show)


-- A Lisp file, read in its own order, written as ML Ouro: its declarations in turn, each after
-- the comments written above it
convertLisp :: FilePath -> Text -> Either OuroError Conversion
convertLisp file source = do
    tokens <- LX.tokenize file source
    let start = case tokens of
                    t : _ -> Tkn.pos t
                    []    -> MP.initialPos file
    (read', _) <- runStateT (collectHigherExpressions []) (ParseState tokens (start, ")"))
    let rewritten = map adjoinCalls read'
        decls     = map snd rewritten
        -- record/adjoin needs std/record, unless a module named record is imported already
        needed    = or (map fst rewritten) && not (any importsRecord decls)
        comments  = commentLines source
        placed    = [ (declLine d, d) | d <- decls ]
        lastImport = case [ line' | (line', PImport _) <- placed ] of
                         [] -> 0
                         ls -> maximum ls
        -- The module's refinements, whose names its export writes as types
        refinements = [ name | PFunction (SomeFunction (Function M.RefinementKind _ name _ _ _ _)) <- decls ]
        withImport line' d = case (needed, line' == lastImport, d) of
                                 (True, True, PImport _) -> printDecl refinements d <> stdApart d <> "import std/record\n"
                                 _otherwise              -> printDecl refinements d
        stdApart d = case rootOf d of
                         Just "std" -> ""
                         _other     -> "\n"
        opening   = case (needed, lastImport) of
                        (True, 0) -> ["import std/record\n"]
                        _other    -> []
        pieces    = [ (rootOf d, comment, comment <> withImport line' d)
                    | ((line', d), previous) <- zip placed (0 : map fst placed)
                    , let comment = commentsBefore comments previous line' ]
        chunks    = opening <> grouped pieces
        trailing = commentsBefore comments (maybe 0 fst (lastOf placed)) maxBound
        written  = T.intercalate "\n" (filter (not . T.null) (chunks <> [trailing]))
    pure (Conversion (T.stripEnd written <> "\n") (concatMap unspelt decls))
    where
    lastOf xs = case reverse xs of
        x : _ -> Just x
        []    -> Nothing

    -- The imports grouped by their root, linked_art/ apart from aat/ and std/: an import with no
    -- comment above it joins the one before it, of the same root, with no blank line between
    grouped = \case
        (Just root, comment, first) : (Just root', "", next) : rest
            | root == root'
            -> grouped ((Just root, comment, first <> next) : rest)
        (_, _, chunk) : rest
            -> chunk : grouped rest
        []
            -> []

    -- An import's root, std of std/text; nothing for any other declaration
    rootOf = \case
        PImport imp -> Just (T.takeWhile (/= '/') (importPath imp))
        _other      -> Nothing


-- adjoin with its additions written loose, (adjoin r :k v :l w), as ML writes it: a call of
-- record/adjoin, its additions one record, record/adjoin r (k = v l = w); a step of a threading
-- has its base given. Whether any was rewritten, as std/record is then imported. Additions of
-- another kind, an element or an inlay among them, are left, unspelt.
adjoinCalls :: ParsedDecl -> (Bool, ParsedDecl)
adjoinCalls = \case
    PFunction (SomeFunction (Function kind pos name doc params result body))
        -> let body' = rewrite body in (body' /= body, PFunction (SomeFunction (Function kind pos name doc params result body')))
    PGraph (Graph pos name body)
        -> let body' = rewrite body in (body' /= body, PGraph (Graph pos name body'))
    other
        -> (False, other)
    where
    rewrite = bottomUp $ \case
        S.Form pos (S.Symbol sPos "adjoin" : items)
            | (base, additions@(_ : _)) <- span (not . isPair) items, length base <= 1, all isPair additions
            -> S.Form pos (S.Symbol sPos "record/adjoin" : base <> [S.Form pos additions])
        other
            -> other

    isPair = \case
        S.Form _ (S.Symbol _ "%attr" : _) -> True
        _other                            -> False

-- An import whose qualifier is record, std/record's or ouro/prim/record's
importsRecord :: ParsedDecl -> Bool
importsRecord = \case
    PImport imp -> M.qualifierOf imp == "record"
    _other      -> False


-- The whole-line comments of a source, by line, their ';' taken off
commentLines :: Text -> [(Int, Text)]
commentLines source =
    [ (n, T.strip (T.dropWhile (== ';') stripped))
    | (n, l) <- zip [1 ..] (T.lines source)
    , let stripped = T.stripStart l
    , ";" `T.isPrefixOf` stripped ]

-- The comments after one line and before another, as one ML comment, with a blank line before
commentsBefore :: [(Int, Text)] -> Int -> Int -> Text
commentsBefore comments after before =
    case [ c | (n, c) <- comments, n > after, n < before ] of
        []    -> ""
        lines' -> "(* " <> T.intercalate "\n   " lines' <> " *)\n"

declLine :: ParsedDecl -> Int
declLine = \case
    PFunction (SomeFunction (Function _ pos _ _ _ _ _)) -> lineOf pos
    PGraph (Graph pos _ _)                              -> lineOf pos
    PImport imp                                         -> lineOf (importPos imp)
    PExport pos _                                       -> lineOf pos
    PInfix fixity                                       -> lineOf (fixityPos fixity)

lineOf :: SourcePos -> Int
lineOf = unPos . sourceLine


-- A declaration as ML Ouro, ending with a line break: a blank line before each definition. The
-- module's refinements are named so its export writes them as types.
printDecl :: [Text] -> ParsedDecl -> Text
printDecl refinements = \case
    PImport imp
        -> "import " <> mlPath (importPath imp) <> foldMap ((" as " <>) . mlName) (importAlias imp) <> "\n"

    -- infix left (<>) above (==): ML's alone, written as it was read
    PInfix (Fixity _ chaining operators above below)
        -> "infix " <> chainingWord chaining <> foldMap ((" " <>) . operatorRef) operators
           <> edges "above" above <> edges "below" below <> "\n"
        where
        chainingWord = \case
            LeftToRight -> "left"
            RightToLeft -> "right"
            NotChaining -> "none"
        edges word = \case
            []  -> ""
            ops -> " " <> word <> foldMap ((" " <>) . operatorRef) ops
        operatorRef op
            | op `elem` ["and", "or", "in"] = op
            | otherwise                     = operatorValue op

    PExport _ names
        -> case map (exported . fst) names of
               first : rest -> T.unlines (("export " <> first) : map ("       " <>) rest)
               []           -> ""
        where
        -- an operator in parentheses after its qualifier, number/(-); a refinement as a type, Titled;
        -- any other name in ML's spelling
        exported name = case (isOperatorName name, name `elem` refinements) of
            (True, _)      -> operatorValue name
            (False, True)  -> typeName name
            (False, False) -> mlName name

    PGraph (Graph _ name body)
        -> "\nlet " <> mlName name <> " : Document =\n" <> T.unlines (bodyLines indentStep Nothing body)

    PFunction (SomeFunction (Function kind _ name doc params result (S.Form _ body)))
        -> case kind of
               M.ProcedureKind  -> procedure name doc params result body
               M.RefinementKind -> refinement name doc params body

    PFunction (SomeFunction (Function _ _ name _ _ _ _))
        -> "\n(* " <> name <> ": a body the printer cannot read *)\n"

    where
    procedure name doc params result body =
        let header = "let " <> mlName name <> foldMap ((" " <>) . param) params
                       <> maybe "" (\(_, t) -> " : " <> typeText t) result <> " ="
        in "\n" <> case (doc, body) of
               (Nothing, [e]) | Just one <- inline e, not (isRecord e), T.length header + T.length one < 110
                   -> header <> " " <> one <> "\n"

               -- A function's body of more lines, under a signature too long for one line, laid
               -- out as F*'s: its parameters, its result's type on a line of its own, then = and
               -- the body, its lines under its first; a shorter signature is kept on the let's line
               (_, [e]) | not (null params), T.length header > 100
                   -> let signature = "let " <> mlName name <> foldMap ((" " <>) . param) params
                          typed     = [ pad indentStep <> ": " <> typeText t | Just (_, t) <- [result] ]
                          after     = indentStep + 2
                          equals    = \case
                              first : rest -> (pad indentStep <> "= " <> T.drop after first) : rest
                              []           -> []
                      in T.unlines (signature : typed <> equals (bodyLines after doc e))
               (_, [e])
                   -> header <> "\n" <> T.unlines (bodyLines indentStep doc e)
               _malformed
                   -> header <> " (* a body the printer cannot read *)\n"

    -- A refinement: its arguments after its name; its subject's type alone, or a set-builder
    refinement name doc params body =
        case params of
            S.Param subject (Just (_, domain)) Nothing : arguments
                -> let header = "refinement " <> typeName name <> foldMap ((" " <>) . param) arguments <> " ="
                       shown  = case body of
                                    []  -> typeText domain
                                    [c] -> "<" <> mlName subject <> " ∈ " <> typeText domain <> " : " <> expr 0 c <> ">"
                                    _   -> "(* a body the printer cannot read *)"
                   in "\n" <> header <> "\n" <> foldMap (\d -> pad indentStep <> "doc " <> quoted d <> "\n") doc
                      <> pad indentStep <> shown <> "\n"
            _noSubject
                -> "\n(* " <> name <> ": a refinement without a typed subject *)\n"

    param = \case
        S.Param name (Just (_, t)) Nothing -> "(" <> mlName name <> " : " <> typeText t <> ")"
        S.Param name Nothing Nothing       -> mlName name
        S.Param name _ (Just _)            -> "(* the pattern parameter " <> name <> " *)"


-- A body's lines at an indentation: its doc first, then a record's lines, or its expression
bodyLines :: Int -> Maybe Text -> S.Expr -> [Text]
bodyLines indent doc e =
    concat [ docLines d | Just d <- [doc] ]
    <> case recordLines e of
           Just items -> recordBlock indent items
           Nothing    -> block indent e
    where
    -- A doc too long for its line written as prose, if prose gives the text back
    docLines d = case (indent + 6 + T.length (quoted d) > 120, proseLines (indent + 4) d) of
        (True, Just (first : rest)) -> (pad indent <> "doc " <> T.stripStart first) : rest
        _oneLine                    -> [pad indent <> "doc " <> quoted d]


-- A text as prose, its 'prose' at a column and its bars in one column, the words wrapped to the
-- line's 120 columns: only where prose's folding gives the very text back, so never a text with
-- a line break, two spaces together, or space at either end
proseLines :: Int -> Text -> Maybe [Text]
proseLines column text =
    let barColumn = column + 6
        width     = max 40 (120 - barColumn - 2)
        wrapped   = wrap width (T.words text)
    in case (not (T.null text) && foldProse wrapped == text, wrapped) of
           (True, first : rest) -> Just ((pad column <> "prose | " <> first) : map (\l -> pad barColumn <> "| " <> l) rest)
           _notLossless         -> Nothing
    where
    wrap width = go []
        where
        go current = \case
            [] -> [T.unwords (reverse current) | not (null current)]
            w : ws | not (null current), T.length (T.unwords (reverse (w : current))) > width
                   -> T.unwords (reverse current) : go [w] ws
                   | otherwise
                   -> go (w : current) ws


-- A record's items: its inlays, include, and its pairs
data Item = Include S.Expr | Pair Text S.Expr

-- The items of a value that is a record as written: its pairs and inlays, a with's base and its
-- pairs, or a threading of withs, the ML's one record for them all
recordLines :: S.Expr -> Maybe [Item]
recordLines = \case
    S.Form _ items@(_ : _)
        | all isItem items
        -> Just (map item items)
    -- (make record :k v …), the Lisp's record made with its pairs, is the record written
    S.Form _ (S.Symbol _ "make" : S.Symbol _ "record" : items@(_ : _))
        | all isItem items
        -> Just (map item items)
    S.Form _ (S.Symbol _ "with" : base : pairs)
        | all isAttr pairs
        -> Just (Include base : map item pairs)
    S.Form _ (S.Symbol _ "->" : base : steps@(_ : _))
        | Just pairs <- traverse withPairs steps
        -> Just (Include base : map item (concat pairs))
    _notARecord
        -> Nothing
    where
    isItem e = isAttr e || isInlay e
    isAttr = \case
        S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str _), _] -> True
        _other                                                -> False
    isInlay = \case
        S.Form _ [S.Symbol _ head', _] -> head' `elem` ["inlay", "%inlay"]
        _other                         -> False
    item = \case
        S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str k), v] -> Pair k v
        S.Form _ [S.Symbol _ "inlay", e]                        -> Include e
        S.Form _ [S.Symbol _ "%inlay", e]                       -> Include e
        other                                                   -> Include other
    withPairs = \case
        S.Form _ (S.Symbol _ "with" : pairs) | all isAttr pairs -> Just pairs
        _notAWith                                               -> Nothing

isRecord :: S.Expr -> Bool
isRecord = isJust . recordLines

-- The elements of a value that is an array as written: (make array …), (array …) as a value,
-- or a list, a form the evaluator reads as one, its first element no function's name
arrayElements :: S.Expr -> Maybe [S.Expr]
arrayElements = \case
    S.Form _ (S.Symbol _ "make" : S.Symbol _ "array" : elements) -> Just elements
    S.Form _ (S.Symbol _ "array" : elements)                     -> Just elements
    S.Form _ items
        | TargetList <- determineBlockTarget items, not (isRecord (S.Form undefinedPos items))
        -> Just items
    _notAnArray
        -> Nothing
    where
    undefinedPos = MP.initialPos ""

-- adjoin's additions written loose, :k v, which ML has no spelling for until adjoin takes a
-- record of them (the switch)
looseAdjoin :: S.Expr -> Bool
looseAdjoin = \case
    -- its base written, or none, a step of a threading
    S.Form _ (S.Symbol _ "adjoin" : additions) -> any isPair additions
    _other                                     -> False
    where
    isPair = \case
        S.Form _ (S.Symbol _ "%attr" : _) -> True
        _other                            -> False

-- A record's lines, its includes first as written, its keys aligned
recordBlock :: Int -> [Item] -> [Text]
recordBlock indent items =
    concatMap line' items
    where
    width = maximum (0 : [ T.length k | Pair k _ <- items ])
    line' = \case
        Include e -> [pad indent <> "include " <> expr 9 e]
        Pair k v  -> case recordLines v of
                         Just inner -> (pad indent <> T.justifyLeft width ' ' k <> " =") : recordBlock (indent + indentStep) inner
                         Nothing    -> let start = indent + width + 3
                                           shown = block start v
                                       in case shown of
                                              first : rest -> (pad indent <> T.justifyLeft width ' ' k <> " = " <> T.stripStart first) : rest
                                              []           -> [pad indent <> k <> " ="]

-- An expression's lines, the first at the indentation: a case, a where, an array down the page
-- or a record go over lines; anything else is one line
block :: Int -> S.Expr -> [Text]
block indent = \case
    -- a case stating its type, in parentheses, the type after them: (x | … ) :: T
    S.Form _ (S.Symbol _ "case" : rest)
        | Just (Just stated, subject, branches) <- caseParts rest
        -> let written = (pad indent <> "(" <> expr 0 subject) : map (branch (indent + 1 + indentStep)) branches
           in init written <> [last written <> ") :: " <> typeOf' stated]
    S.Form _ (S.Symbol _ "case" : subject : branches)
        -> (pad indent <> expr 0 subject) : map (branch (indent + indentStep)) branches
    S.Form _ [S.Symbol _ "let", S.Form _ bindings, body]
        -> block indent body <> whereBlock indent (pairsOf bindings)
    -- An array down the page when it holds a record, or would pass the line's 120 columns
    e | Just elements@(_ : _) <- arrayElements e
      , maybe True (\one -> indent + T.length one > 118) (inline e)
        -> arrayDown indent elements
    e | Just items <- recordLines e
        -> recordBlock indent items

    -- A text too long for its line, as prose
    S.Literal _ (S.Str text)
        | indent + T.length (quoted text) > 120
        , Just written <- proseLines indent text
        -> written

    -- A call whose last argument is a text too long for the line: the call, then the text as
    -- prose on the line below it, deeper, where a call goes on
    e@(S.Form _ (f : args@(_ : _)))
        | S.Literal _ (S.Str text) <- last args
        , not (isRecord e), Nothing <- arrayElements e
        , indent + T.length (expr 0 e) > 120
        , Just written <- proseLines (indent + indentStep) text
        -> (pad indent <> expr 9 (S.Form (S.exprPos e) (f : init args))) : written

    e
        -> [pad indent <> expr 0 e]
    where
    branch at = \case
        S.Form _ [h, result] -> pad at <> "| " <> caseHead h <> " = " <> expr 0 result
        other                -> pad at <> "(* a case branch the printer cannot read: " <> T.pack (show other) <> " *)"
    pairsOf = \case
        S.Form _ [S.Symbol _ "%binder", S.Literal _ (S.Str name)] : value : rest -> (name, value) : pairsOf rest
        _rest                                                                     -> []
    typeOf' t = either (const (expr 10 t)) typeText (S.readType t)

-- A case's parts after its word: the type it states, if it states one, (case ⊢ T x …), its
-- subject and its branches
caseParts :: [S.Expr] -> Maybe (Maybe S.Expr, S.Expr, [S.Expr])
caseParts = \case
    S.Symbol _ mark : stated : subject : branches
        | mark `elem` ["assert", "⊢"] -> Just (Just stated, subject, branches)
    subject : branches                -> Just (Nothing, subject, branches)
    []                                -> Nothing

-- where, its bindings aligned under the first
whereBlock :: Int -> [(Text, S.Expr)] -> [Text]
whereBlock indent bindings =
    zipWith (\i (name, value) -> pad indent <> (if i == (0 :: Int) then "where " else "      ") <> T.justifyLeft width ' ' (mlName name) <> " = " <> expr 0 value)
            [0 ..] bindings
    where
    width = maximum (0 : map (T.length . mlName . fst) bindings)

-- An array's elements down the page, --- between them, a record's pairs aligned: '[' before the
-- first line and ']' after the last
arrayDown :: Int -> [S.Expr] -> [Text]
arrayDown indent elements =
    let inner = indent + 2
        shown = [ case recordLines e of
                      Just items -> recordBlock inner items
                      Nothing    -> block inner e
                | e <- elements ]
    in case concat (intersperse [pad inner <> "---"] shown) of
           []           -> [pad indent <> "[ ]"]
           first : rest -> closed ((pad indent <> "[ " <> T.stripStart first) : rest)
    where
    -- ']' after the last line, or on a line of its own after prose, whose lines run to their end
    closed ls = case proseLine (last ls) of
        True  -> ls <> [pad indent <> "]"]
        False -> init ls <> [last ls <> " ]"]

    proseLine l = let s = T.stripStart l in "| " `T.isPrefixOf` s || "prose | " `T.isInfixOf` s


-- An expression on one line, if it can be: no record, case or where in it
inline :: S.Expr -> Maybe Text
inline e
    | multiLine e = Nothing
    | otherwise   = Just (expr 0 e)
    where
    multiLine = \case
        S.Form _ (S.Symbol _ "case" : _)       -> True
        S.Form _ (S.Symbol _ "let" : _)        -> True
        x | isRecord x                         -> True
        S.Form _ xs                            -> any multiLine xs
        S.Asserted _ _ x                       -> multiLine x
        _leaf                                  -> False


-- An expression on one line, at a precedence: 0 fn, 1 ::, 2 |> and with, 3 or, 4 and, 5 the
-- comparisons and ∈, 6 ++, 7 + -, 8 * /, 9 application, 10 an atom. Parenthesised where its
-- place is tighter than it.
expr :: Int -> S.Expr -> Text
expr context e =
    let (level, text) = shown e
    in case level < context of
           True  -> "(" <> text <> ")"
           False -> text
    where
    shown :: S.Expr -> (Int, Text)
    shown = \case
        -- an operator as a value is written in parentheses, (+); any other name in ML's spelling
        S.Symbol _ name
            | isOperatorName name     -> (10, operatorValue name)
            | otherwise               -> (10, mlName name)
        S.Literal _ literal           -> (10, literalText literal)
        S.Hole _ hole                 -> (10, mlHole hole)
        S.Asserted _ t x              -> (1, expr 2 x <> " :: " <> typeText t)
        S.Required _ _ _ x            -> shown x
        -- a type given as a value: a name alone, Number, or any other in ( ), (Gt 1)
        S.TypeValue _ t               -> case T.any (== ' ') (typeText t) of
                                             True  -> (10, "(" <> typeText t <> ")")
                                             False -> (10, typeText t)
        -- a chain as written, its operators in turn: the grouping pass's to group
        S.Chain _ first rest          -> (1, expr 2 first <> foldMap (\(S.Operator _ op, x) -> " " <> op <> " " <> expr 2 x) rest)

        -- infix as written, left to right
        S.Form pos (S.Symbol _ "%infix" : first : rest)
            -> shown (foldl (\acc (op, operand) -> S.Form pos [op, acc, operand]) first (pairs rest))

        -- An operator: an operand that is itself an operation is bare only where the partial
        -- order groups it so, tighter than this one, or of its family on its associative side;
        -- else it is parenthesised, as the parser would ask
        S.Form _ [S.Symbol _ op, a, b]
            | Just (sign, level, assoc) <- lookup op binary
            -> let operand side x = case operatorOf x of
                       Just inner | bare inner side -> expr 0 x
                       Just _                       -> "(" <> expr 0 x <> ")"
                       Nothing                      -> expr (level + 1) x
                   bare inner side = tighterIn builtinFixities inner op
                                     || (alike builtinFixities inner op && sameSide side)
                   sameSide side = case (assoc, side) of
                       (L, LeftSide)  -> True
                       (R, RightSide) -> True
                       _otherwise     -> False
               in (level, operand LeftSide a <> " " <> sign <> " " <> operand RightSide b)

        S.Form _ [S.Symbol _ "assert", x, t] -> (1, expr 2 x <> " :: " <> typeOf t)
        S.Form _ [S.Symbol _ "in", x, t]     -> (5, expr 6 x <> " ∈ " <> typeOf t)

        -- the empty record: empty, its kind written beside it
        S.Form _ [S.Symbol _ "make", S.Symbol _ "record"]
            -> (1, "empty :: Record")
        S.Form p (S.Symbol _ "make" : S.Symbol _ "record" : items@(_ : _))
            -> shown (S.Form p items)

        -- a case inside an expression, on one line in parentheses, its stated type after it:
        -- (x | h = r | otherwise = e) :: T
        S.Form _ (S.Symbol _ "case" : rest)
            | Just (stated, subject, branches) <- caseParts rest
            , Just written <- traverse inlineBranch branches
            -> ( maybe 10 (const 1) stated
               , "(" <> expr 0 subject <> foldMap (" | " <>) written <> ")" <> foldMap ((" :: " <>) . typeOf) stated )
        x | Just elements <- arrayElements x
            -> (10, case elements of
                        [] -> "[ ]"
                        _  -> "[ " <> T.intercalate " | " (map (expr 1) elements) <> " ]")
        x | looseAdjoin x
            -> (10, "(* adjoin with its additions written loose, which ML writes once adjoin takes a record of them *)")

        -- a range, Haskell's: [1 .. n]
        S.Form _ [S.Symbol _ "%range", start, end]
            -> (10, "[" <> expr 1 start <> " .. " <> expr 1 end <> "]")

        -- a let inside an expression: ( body where a = 1; b = 2 )
        S.Form _ [S.Symbol _ "let", S.Form _ bindings, body]
            | Just written <- bindingsOf bindings
            -> (10, "(" <> expr 0 body <> " where " <> T.intercalate "; " [ mlName n <> " = " <> expr 1 v | (n, v) <- written ] <> ")")

        S.Form _ [S.Symbol _ "fn", S.Form _ params, body]
            -> (0, "fn " <> T.unwords (map fnParam params) <> " => " <> expr 0 body)

        -- a threading: its steps after |>, a with among them as with
        S.Form _ (S.Symbol _ "->" : first : steps)
            -> (2, expr 2 first <> foldMap step steps)
        S.Form _ (S.Symbol _ "with" : base : pairs')
            | Just written <- traverse withPair pairs'
            -> (2, expr 2 base <> foldMap (" with " <>) written)

        -- a record inside an expression, on one line: ( k = v; l = w )
        S.Form _ items@(_ : _)
            | Just written <- traverse inlineItem items
            -> (10, "(" <> T.intercalate "; " written <> ")")

        -- a call
        S.Form _ (f : args@(_ : _))
            -> (9, expr 10 f <> foldMap ((" " <>) . expr 10) args)
        S.Form _ [f]
            -> shown f
        S.Form _ []
            -> (10, "(* nothing *)")

    step = \case
        S.Form _ (S.Symbol _ "with" : pairs') | Just written <- traverse withPair pairs'
            -> foldMap (" with " <>) written
        x | looseAdjoin x
            -> " (* |> adjoin with its additions written loose, which ML writes once adjoin takes a record of them *)"
        S.Form _ (f : args)
            -> " |> " <> expr 10 f <> foldMap ((" " <>) . expr 10) args
        f   -> " |> " <> expr 10 f

    -- A let's bindings, name and value in turn
    bindingsOf = \case
        S.Form _ [S.Symbol _ "%binder", S.Literal _ (S.Str name)] : value : rest -> ((name, value) :) <$> bindingsOf rest
        []                                                                        -> Just []
        _malformed                                                                -> Nothing

    -- An item of a record on one line: a pair, or an include
    inlineItem = \case
        S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str k), v] -> Just (k <> " = " <> expr 1 v)
        S.Form _ [S.Symbol _ i, base] | i `elem` ["inlay", "%inlay"] -> Just ("include " <> expr 10 base)
        _notAnItem                                              -> Nothing

    withPair = \case
        S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str k), v] -> Just (k <> " = " <> expr 3 v)
        _notAPair                                               -> Nothing

    pairs = \case
        op : operand : more -> (op, operand) : pairs more
        _rest               -> []

    -- A type written in an expression, after ∈ or ::
    typeOf t = either (const (expr 10 t)) typeText (S.readType t)

    inlineBranch = \case
        S.Form _ [h, result] -> Just (caseHead h <> " = " <> expr 0 result)
        _notABranch          -> Nothing

    -- A fn's parameter: a name, or one typed as a definition's is, (n : Number), from the Lisp's
    -- <n ⊢ number>, read or after Canon
    fnParam = \case
        S.Form _ [S.Symbol _ "%infix", S.Symbol _ name, S.Symbol _ op, t]
            | op `elem` ["⊢", "assert"]      -> "(" <> mlName name <> " : " <> typeOf t <> ")"
        S.Asserted _ t (S.Symbol _ name)     -> "(" <> mlName name <> " : " <> typeText t <> ")"
        other                                -> expr 10 other

data Assoc = L | R | N

data Side = LeftSide | RightSide

-- The operator an expression applies at its root, in the compiler's spelling, if it is an operation
operatorOf :: S.Expr -> Maybe Text
operatorOf = \case
    S.Form _ [S.Symbol _ op, _, _] | Just _ <- lookup op binary   -> Just op
    S.Form _ [S.Symbol _ "%infix", _, S.Symbol _ op, _]
        | Just _ <- lookup op binary                               -> Just op
    S.Form _ [S.Symbol _ "%infix", _, S.Symbol _ "in", _]         -> Just "in"
    _notAnOperation                                                -> Nothing

binary :: [(Text, (Text, Int, Assoc))]
binary =
    [ ("++", ("++", 6, L)), ("+", ("+", 7, L)), ("-", ("-", 7, L)), ("*", ("*", 8, L)), ("/", ("/", 8, L))
    , ("and", ("and", 4, R)), ("or", ("or", 3, R))
    , ("eq", ("==", 5, N)), ("neq", ("!=", 5, N)), ("lt", ("<", 5, N)), ("leq", ("<=", 5, N))
    , ("gt", (">", 5, N)), ("geq", (">=", 5, N)) ]

-- A case's head: a pattern, otherwise, a value's singleton, or a type asked
caseHead :: S.Expr -> Text
caseHead = \case
    S.Symbol _ "otherwise"                  -> "otherwise"
    S.Form _ holes | all isHole holes, not (null holes)
                                            -> "[" <> T.intercalate " | " [ mlHole h | S.Hole _ h <- holes ] <> "]"
    S.Hole _ hole                           -> mlHole hole
    S.Literal _ literal                     -> literalText literal
    written                                 -> either (const (expr 10 written)) typeText (S.readType written)
    where
    isHole = \case
        S.Hole _ _ -> True
        _other     -> False

-- Whether ML spells a case's head: otherwise, an array's holes, a hole, a literal, or a type; a
-- value pattern, ((:found ()) ?..rest), is none of them
headSpelt :: S.Expr -> Bool
headSpelt = \case
    S.Symbol _ "otherwise"                  -> True
    S.Form _ holes@(_ : _) | all isHole holes -> True
    S.Hole _ _                              -> True
    S.Literal _ _                           -> True
    written                                 -> either (const False) (const True) (S.readType written)
    where
    isHole = \case
        S.Hole _ _ -> True
        _other     -> False


-- Types

-- A type on one line, as messages write it too (see 'R.renderType'). A relation given a value
-- computed, (gt (+ limit 1)), has it written as an expression, its names values', Gt (limit + 1)
typeText :: R.Type -> Text
typeText = \case
    R.Applied name args | any computed args
        -> R.renderType (R.Applied name []) <> foldMap ((" " <>) . argument) args
    other
        -> R.renderType other
    where
    computed = \case
        R.Applied op _ -> isOperatorName op
        _other         -> False

    argument a = case (computed a, R.renderType a) of
        (True, _)                                    -> "(" <> valueOf a <> ")"
        (False, written) | T.any (== ' ') written    -> "(" <> written <> ")"
                         | otherwise                 -> written

    valueOf = \case
        R.Applied op [x, y] | isOperatorName op -> valueOf x <> " " <> op <> " " <> valueOf y
        R.Named (R.RDefined n)                  -> mlName n
        R.Is (R.IsNumber n)                     -> numberText n
        R.Is (R.IsText s)                       -> quoted s
        other                                   -> R.renderType other


-- Names, literals and layout

-- A value's name, or a path's, in ML's spelling (see 'valueName')
mlName :: Text -> Text
mlName = valueName

mlPath :: Text -> Text
mlPath = valueName

mlHole :: Text -> Text
mlHole hole = case T.stripPrefix "?.." hole of
    Just name -> "?.." <> mlName name
    Nothing   -> "?" <> mlName (T.dropWhile (== '?') hole)

literalText :: S.LiteralValue -> Text
literalText = \case
    S.Str s     -> quoted s
    S.Num n     -> numberText n
    S.Bool True -> "true"
    S.Bool _    -> "false"
    S.EmptyArr  -> "[ ]"
    S.EmptyRec  -> "(empty :: Record)"

-- How far a block stands right of what opens it: ML Ouro indents by two
indentStep :: Int
indentStep = 2

pad :: Int -> Text
pad n = T.replicate n " "


-- The forms the ML has no spelling for yet, each where it was: written as a comment in the
-- conversion, and listed
unspelt :: ParsedDecl -> [(SourcePos, Text)]
unspelt = \case
    PFunction (SomeFunction (Function _ pos name _ params _ body))
        -> [ (pos, "the definition " <> name <> ", an ML keyword") | mlName name `elem` mlKeywords ]
           <> concatMap (paramUnspelt pos) params <> exprUnspelt body
    PGraph (Graph _ _ body)                                     -> exprUnspelt body
    _other                                                      -> []
    where
    paramUnspelt pos = \case
        S.Param name _ (Just pattern) -> [(S.exprPos pattern, "the pattern parameter " <> name)]
        S.Param name _ _
            | mlName name `elem` mlKeywords -> [(pos, "the parameter " <> name <> ", an ML keyword")]
        _plain                        -> []

    mlKeywords = [ "let", "refinement", "import", "export", "include", "doc", "prose", "fn", "where", "with"
                 , "and", "or", "otherwise", "in", "true", "false", "empty" ]
    exprUnspelt = \case
        x@(S.Form pos _) | looseAdjoin x     -> [(pos, "adjoin with its additions written loose")]
        S.Form _ xs@(S.Symbol _ "case" : rest)
            -> [ (S.exprPos h, "a value pattern heading a case branch")
               | S.Form _ [h, _] <- branchesOf rest, not (headSpelt h) ]
               <> concatMap exprUnspelt xs
        S.Form _ xs                          -> concatMap exprUnspelt xs
        S.Asserted _ _ x                     -> exprUnspelt x
        _leaf                                -> []

    -- A case's branches, after its subject, and its stated type if it states one
    branchesOf = \case
        S.Symbol _ "assert" : _written : _subject : branches -> branches
        _subject : branches                                  -> branches
        []                                                   -> []
