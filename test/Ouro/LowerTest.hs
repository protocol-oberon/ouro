{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedStrings #-}

-- The typed surface tree lowered: each shape the parser writes, built by hand as a Term and
-- lowered, is the tree the parser reads from its source, positions set aside. The parser's own
-- move to Term tests positions too, its old tree against its new on every source.
module Ouro.LowerTest
( lowering
) where

import qualified Data.Map.Strict                             as Map
import           Data.Text                                   (Text)
import qualified Data.Text                                   as T
import           Hedgehog
import           Language.Ouroboros.Internal.Core.Module     (HigherExpression (..), Module (..))
import           Language.Ouroboros.Internal.Core.Term.Lower (lower)
import           Language.Ouroboros.Internal.Core.Term.Span
import           Language.Ouroboros.Internal.Core.Term.Types
import qualified Language.Ouroboros.Internal.Core.Tree       as S
import qualified Language.Ouroboros.Internal.Core.Type       as R
import qualified Language.Ouroboros.Internal.Syntax.Parser   as ML
import           Text.Megaparsec                             (SourcePos (..), mkPos)


lowering :: Group
lowering = Group "Lowering: a Term written back as the parser writes S.Expr"
    [ ("a name",                        writtenAs "x"                       (Name p "x"))
    , ("a text",                        writtenAs "\"Olympia\""             (Lit p (Str "Olympia")))
    , ("a number",                      writtenAs "1863"                    (Lit p (Num 1863)))
    , ("a boolean",                     writtenAs "true"                    (Lit p (Bool True)))
    , ("an operator as a value",        writtenAs "(+)"                     (Name p "+"))
    , ("a call",                        writtenAs "f a b"                   (Apply p (Name p "f") [Name p "a", Name p "b"]))
    , ("a chain, before fixity",        writtenAs "a + b * c"               (Chain p (Name p "a") [(op "+", Operand (Name p "b")), (op "*", Operand (Name p "c"))]))
    , ("a question, its type after ∈",  writtenAs "x ∈ Number"              (Chain p (Name p "x") [(op "in", Asked (TName p "number"))]))
    , ("a fn",                          writtenAs "fn x => x"               (Fn p [Plain p "x"] (Name p "x")))
    , ("a fn, its parameter typed",     writtenAs "fn (x : Number) => x"    (Fn p [Typed p "x" (TName p "number")] (Name p "x")))
    , ("a case, a value and otherwise", writtenAs "x | 1 = \"one\" | otherwise = \"other\""
                                            (Case p (Name p "x") [ Branch p (TypeHead (TLit p (Num 1))) (Lit p (Str "one"))
                                                                 , Branch p (Otherwise p) (Lit p (Str "other")) ]))
    , ("a case, an array pattern",      writtenAs "xs | [ ?x | ?..rest ] = x | otherwise = 0"
                                            (Case p (Name p "xs") [ Branch p (ArrayPat p [PatBinder p "?x", PatBinder p "?..rest"]) (Name p "x")
                                                                  , Branch p (Otherwise p) (Lit p (Num 0)) ]))
    , ("a pattern within a pattern",    writtenAs "xs | [ [ 1 | ?b ] | ?..rest ] = b | otherwise = 0"
                                            (Case p (Name p "xs") [ Branch p (ArrayPat p [PatNested p [PatLit p (Num 1), PatBinder p "?b"], PatBinder p "?..rest"]) (Name p "b")
                                                                  , Branch p (Otherwise p) (Lit p (Num 0)) ]))
    , ("a case, a binder alone",        writtenAs "x | ?y = y"              (Case p (Name p "x") [Branch p (BinderHead p "?y") (Name p "y")]))
    , ("a case, a relation",            writtenAs "x | Gt 3 = 1 | otherwise = 0"
                                            (Case p (Name p "x") [ Branch p (TypeHead (TApply p (TName p "gt") [TLit p (Num 3)])) (Lit p (Num 1))
                                                                 , Branch p (Otherwise p) (Lit p (Num 0)) ]))
    , ("a case, a typed binder",        writtenAs "x | (?n : Integer) = n | otherwise = 0"
                                            (Case p (Name p "x") [ Branch p (TypeHead (TTyped p p "?n" (TName p "integer"))) (Name p "n")
                                                                 , Branch p (Otherwise p) (Lit p (Num 0)) ]))
    , ("a where",                       writtenAs "x where x = 1"           (Where p [(p, "x", Lit p (Num 1))] (Name p "x")))
    , ("a record on one line",          writtenAs "(a = 1; b = 2)"          (Record p [Pair p "a" (Lit p (Num 1)), Pair p "b" (Lit p (Num 2))]))
    , ("a record with an include",      writtenAs "(include base; b = 2)"   (Record p [Include p (Name p "base"), Pair p "b" (Lit p (Num 2))]))
    , ("an array",                      writtenAs "[ x | y ]"               (Array p [Name p "x", Name p "y"]))
    , ("an array of literals",          writtenAs "[ 1 2 3 ]"               (Array p [Lit p (Num 1), Lit p (Num 2), Lit p (Num 3)]))
    , ("a range",                       writtenAs "[ 1 .. 4 ]"              (Range p (Lit p (Num 1)) (Lit p (Num 4))))
    , ("empty, made a record",          writtenAs "empty :: Record"         (Empty p EmptyRecord))
    , ("empty, made an array",          writtenAs "empty :: Array"          (Empty p EmptyArray))
    , ("empty, made and its elements asserted", writtenAs "empty :: Array Text"
                                            (Assert p (Empty p EmptyArray) (TApply p (TName p "array") [TName p "text"])))
    , ("empty, made and asserted",      writtenAs "empty :: Record a ↦ Text .."
                                            (Assert p (Empty p EmptyRecord) (TRecord p R.Open [Maplet p "a" (TName p "text")])))
    , ("an assertion",                  writtenAs "1 :: Integer"            (Assert p (Lit p (Num 1)) (TName p "integer")))
    , ("a with",                        writtenAs "r with a = 1 with b = 2" (With p (Name p "r") [WithPair p p "a" (Lit p (Num 1)), WithPair p p "b" (Lit p (Num 2))]))
    , ("a pipeline",                    writtenAs "x |> f a"                (Pipe p (Name p "x") [StepCall (Apply p (Name p "f") [Name p "a"])]))
    , ("a pipeline, a name a step",     writtenAs "x |> f"                  (Pipe p (Name p "x") [StepCall (Name p "f")]))
    , ("a pipeline with a with",        writtenAs "x |> f with a = 1"       (Pipe p (Name p "x") [StepCall (Name p "f"), StepWith (WithPair p p "a" (Lit p (Num 1)))]))
    , ("a type given as a value",       writtenAs "asks Number"             (Apply p (Name p "asks") [Given p (R.Named R.RNumber)]))
    , ("a relation given as a value",   writtenAs "asks (Gt 3)"             (Apply p (Name p "asks") [Given p (R.Applied "gt" [R.Is (R.IsNumber 3)])]))
    , ("a closed record type",          typedAs "Record a ↦ Text"          (TRecord p R.Closed [Maplet p "a" (TName p "text")]))
    , ("an open record type",           typedAs "Record a ↦ Text .."       (TRecord p R.Open [Maplet p "a" (TName p "text")]))
    , ("Record alone",                  typedAs "Record"                   (TRecord p R.Open []))
    , ("a type applied",                typedAs "Array Text"               (TApply p (TName p "array") [TName p "text"]))
    , ("a union",                       typedAs "Number ∪ Text"            (TUnion p (TName p "number") (TName p "text")))
    , ("an intersection",               typedAs "Integer ∩ Gt 0"           (TInter p (TName p "integer") (TApply p (TName p "gt") [TLit p (Num 0)])))
    , ("a difference",                  typedAs "Number ∖ Integer"         (TMinus p (TName p "number") (TName p "integer")))
    , ("Has a key",                     typedAs "Has year"                 (THas p p "year"))
    , ("a value in a type",             typedAs "\"oil\""                  (TLit p (Str "oil")))
    , ("a computed argument",           typedAs "Gt (limit + 1)"           (TApply p (TName p "gt") [TComputed (Apply p (Name p "+") [Name p "limit", Lit p (Num 1)])]))
    , ("an offset is made a line and a column from its declaration's start", withTests 1 . property $
          S.exprPos (lower placed (Name (spanAt 10) "x")) === SourcePos "m.ouro" (mkPos 3) (mkPos 3))
    , ("a tab before an offset moves its column to the next multiple of 8", withTests 1 . property $
          S.exprPos (lower placed (Name (spanAt 17) "yy")) === SourcePos "m.ouro" (mkPos 4) (mkPos 9))
    , ("a fold reaches every node's annotation, a type's within a term", withTests 1 . property $
          length (Assert p (Apply p (Name p "f") [Name p "a"]) (TApply p (TName p "gt") [TLit p (Num 1)])) === 7)
    ]
    where
    p = spanAt 0
    op = Operator p

    -- let f begins at offset 2, x at 12 on line 3, and yy at 19 on line 4, after a tab
    placed = Origin (DeclKey "m" (Defined "f")) "m.ouro" 2 (lineIndex "a\nlet f =\n  x = 1\n\tyy")


-- A span of nothing, the given characters into its declaration
spanAt :: Int -> Span
spanAt offset = Span offset 0

-- The declaration the cases are counted from, the document out of the source they are read in
origin :: Origin
origin = Origin (DeclKey "lower" (Defined "out")) "lower.ouro" 0 (lineIndex "")


-- The value written for r, read by the parser, is the term lowered, positions set aside
writtenAs :: Text -> Term Span -> Property
writtenAs source term = withTests 1 . property $
    case valueOfR source of
        Right parsed -> erased (lower origin term) === erased parsed
        Left err     -> annotate err >> failure

-- A type asserted of 1, read by the parser, is the term lowered, positions set aside
typedAs :: Text -> TypeTerm Span -> Property
typedAs source written = writtenAs ("1 :: " <> source) (Assert (spanAt 0) (Lit (spanAt 0) (Num 1)) written)


-- The tree the parser reads for r in a document out = r = source, before fixity groups it
valueOfR :: Text -> Either String S.Expr
valueOfR source = do
    m <- either (Left . show) Right (ML.parseModule "lower.ouro" ("let out : Document =\n  r = " <> source <> "\n"))
    case Map.lookup "out" (_graphRegistry m) of
        Just (Graph _ _ body) -> maybe (Left ("no r in " <> show body)) Right (keyed body)
        Nothing               -> Left "no document out"
    where
    keyed = \case
        S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str "r"), value] -> Just value
        S.Form _ xs                                                -> firstJust (map keyed xs)
        _leaf                                                      -> Nothing
    firstJust = foldr (\x rest -> maybe rest Just x) Nothing


-- A tree shown with its positions set aside
erased :: S.Expr -> Text
erased = strip . T.pack . show
    where
    strip t = case T.breakOn "SourcePos {" t of
        (before, rest) | T.null rest -> before
                       | otherwise   -> before <> "@" <> strip (T.drop 1 (T.dropWhile (/= '}') rest))
