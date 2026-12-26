{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

{-|
Description : Operators' order, declared, and the pass grouping operator chains by it
Stability   : internal
-}
-- Operators' order, and the pass that groups ML Ouro's operator chains by it. The order is
-- declared, by infix lines (see 'Fixity'), the built-ins' here and a module's with its own
-- operators, and not transitive, as Fortress's: two operators are ordered by an edge declared
-- between them, or by being alike, never by a path through a third.
--
-- The parser reads a chain flat, 'S.Chain', its operands and operators in turn. This pass, run
-- once a module's imports are loaded and before Canon, groups each by the order: an operator and
-- the operator at the root of each of its operands must be ordered, or that operand is written in
-- parentheses; where they are not, it stops, saying both groupings. It writes the forms the Lisp
-- writes, so nothing after it meets a chain.
module Language.Ouroboros.Internal.Syntax.Fixity
( builtinFixities
, Step (..)
, step
, tighterIn
, alike
, groupModule
, groupExpr
, coherent
) where

import           Data.Foldable                                  (traverse_)
import           Data.Function                                  ((&))
import           Data.List                                      (find)
import qualified Data.Map                                       as Map
import           Data.Text                                      (Text)
import qualified Data.Text                                      as T
import           Language.Ouroboros.Internal.Core.Error         (OuroError (..))
import           Language.Ouroboros.Internal.Core.Module        (Associativity (..), Declaration (..), Fixity (..),
                                                                 HigherExpression (..), Module, SomeFunction (..),
                                                                 fixities, functionRegistry, graphRegistry)
import           Language.Ouroboros.Internal.Core.Names         (operatorSign)
import qualified Language.Ouroboros.Internal.Core.Tree          as S
import           Language.Ouroboros.Internal.Diagnostic.Message (lexicalError, withBlurb)
import           Lens.Micro.Platform                            ((.~), (^.))
import           Text.Megaparsec                                (SourcePos, initialPos)


-- The built-in operators' infix lines, as ouro/prim declares them: * and / above + and -; the
-- comparisons and ∈ below the arithmetic and ++, and never chaining; and below every one of those,
-- or below them and and. ++ has no edge with + - * /. Every edge written out, the order not being
-- transitive.
builtinFixities :: [Fixity]
builtinFixities =
    [ line LeftToRight ["*", "/"]       []           []
    , line LeftToRight ["+", "-"]       []           ["*", "/"]
    , line LeftToRight ["++"]           []           []
    , line NotChaining comparisons      []           (arithmetic <> ["++"])
    , line NotChaining ["in"]           []           (arithmetic <> ["++"])
    , line RightToLeft ["and"]          []           (comparisons <> ["in"] <> arithmetic <> ["++"])
    , line RightToLeft ["or"]           []           (["and"] <> comparisons <> ["in"] <> arithmetic <> ["++"])
    ]
    where
    line = Fixity (initialPos "ouro/prim")
    comparisons = ["eq", "neq", "lt", "leq", "gt", "geq"]
    arithmetic  = ["*", "/", "+", "-"]


-- What the operator waiting does when the next arrives: applies first, waits for it, or meets one
-- it has no order with, or one alike that does not chain
data Step = Reduce | Shift | Refuse | Unchained

-- The step between the operator waiting and the next, by the lines in scope
step :: [Fixity] -> Text -> Text -> Step
step lines' waiting next =
    case (lineOf lines' waiting, lineOf lines' next) of
        (Just a, Just b) | a == b -> case associativity a of
                                         LeftToRight -> Reduce
                                         RightToLeft -> Shift
                                         NotChaining -> Unchained
        _otherLines
            | tighterIn lines' waiting next -> Reduce
            | tighterIn lines' next waiting -> Shift
            | otherwise                     -> Refuse

-- Whether one operator is declared tighter than another, by an edge either's line declares
tighterIn :: [Fixity] -> Text -> Text -> Bool
tighterIn lines' a b =
    maybe False (\l -> b `elem` fixityAbove l) (lineOf lines' a)
    || maybe False (\l -> a `elem` fixityBelow l) (lineOf lines' b)

-- Whether two operators are alike, named on one line
alike :: [Fixity] -> Text -> Text -> Bool
alike lines' a b = case (lineOf lines' a, lineOf lines' b) of
    (Just x, Just y) -> x == y
    _notBoth         -> False

lineOf :: [Fixity] -> Text -> Maybe Fixity
lineOf lines' op = find (\l -> op `elem` fixityOperators l) lines'


-- Every chain of a module grouped, by the lines in scope: the built-ins', its imports' and its own
groupModule :: [Fixity] -> Module -> Either OuroError Module
groupModule inScope m = do
    functions <- traverse groupFunction (m ^. functionRegistry)
    graphs    <- traverse groupGraph (m ^. graphRegistry)
    pure (m & functionRegistry .~ functions & graphRegistry .~ graphs)
    where
    lines' = inScope <> m ^. fixities

    groupFunction :: SomeFunction -> Either OuroError SomeFunction
    groupFunction (SomeFunction (Function kind pos name doc params result body)) =
        SomeFunction . Function kind pos name doc params result <$> groupExpr lines' body

    groupGraph :: HigherExpression 'GraphExpr -> Either OuroError (HigherExpression 'GraphExpr)
    groupGraph (Graph pos name body) = Graph pos name <$> groupExpr lines' body

groupExpr :: [Fixity] -> S.Expr -> Either OuroError S.Expr
groupExpr lines' = \case
    S.Chain _ first rest   -> do
                              operands <- traverse (groupExpr lines') (first : map snd rest)
                              grouped lines' (zip (map fst rest) (drop 1 operands)) (head' operands)
    S.Form pos xs          -> S.Form pos <$> traverse (groupExpr lines') xs
    S.Asserted pos t x     -> S.Asserted pos t <$> groupExpr lines' x
    S.Required pos t r x   -> S.Required pos t r <$> groupExpr lines' x
    leaf                   -> Right leaf
    where
    head' = \case
        e : _ -> e
        []    -> S.Form (initialPos "") []

-- The operands and operators, grouped by a stack, as the shunting-yard does it: each operator
-- compared with the one waiting, never chosen between where they have no order
grouped :: [Fixity] -> [(S.Operator, S.Expr)] -> S.Expr -> Either OuroError S.Expr
grouped lines' rest first = go [first] [] rest
    where
    go operands ops = \case
        [] -> Right (finish operands ops)
        (op@(S.Operator pos name), operand) : more
            -> case ops of
                   waiting@(S.Operator _ waitingName) : _
                       -> case step lines' waitingName name of
                              Reduce    -> go (reduce operands waiting) (drop 1 ops) ((op, operand) : more)
                              Shift     -> go (operand : operands) (op : ops) more
                              Refuse    -> Left (unordered pos waitingName name)
                              Unchained -> Left (unchained pos name)
                   []  -> go (operand : operands) [op] more

    finish operands = \case
        []            -> case operands of
                             e : _ -> e
                             []    -> first
        waiting : ops -> finish (reduce operands waiting) ops

    reduce (b : a : operands) op = applied op a b : operands
    reduce operands _            = operands

-- The forms the Lisp writes: a comparison or ∈ infix, for Canon; any other operator a call of it
applied :: S.Operator -> S.Expr -> S.Expr -> S.Expr
applied (S.Operator pos name) a b
    | name `elem` ["eq", "neq", "lt", "leq", "gt", "geq", "in"] = S.Form pos [S.Symbol pos "%infix", a, S.Symbol pos name, b]
    | otherwise                                                = S.Form pos [S.Symbol pos name, a, b]

unordered :: SourcePos -> Text -> Text -> OuroError
unordered pos first second =
    let (a, b) = (operatorSign first, operatorSign second)
    in lexicalError (a <> " and " <> b <> " have no order between them, so which applies first is not guessed.")
       & withBlurb ("Perhaps group one with ( ): (x " <> a <> " y) " <> b <> " z, or x " <> a <> " (y " <> b <> " z).")
       & OuroError pos

unchained :: SourcePos -> Text -> OuroError
unchained pos name =
    let sign = operatorSign name
    in lexicalError (sign <> " does not chain.")
       & withBlurb ("Perhaps write each pair, (x " <> sign <> " y) and (y " <> sign <> " z), or group one with ( ).")
       & OuroError pos


-- The lines in scope, checked as a module's imports are loaded: each operator declared once; a
-- module's lines naming only its own operators, their edges naming any; and no two lines ordering a
-- pair both ways
coherent :: [Fixity] -> Module -> Either OuroError ()
coherent inScope m = do
    traverse_ declaredOnce allLines
    traverse_ ownOperator (m ^. fixities)
    traverse_ oneWay [ (a, b) | l <- allLines, a <- fixityOperators l, b <- fixityAbove l <> fixityBelow l ]
    where
    allLines = inScope <> m ^. fixities

    declaredOnce l = case [ (op, other) | op <- fixityOperators l, other <- allLines, other /= l, op `elem` fixityOperators other ] of
        (op, other) : _ -> Left (lexicalError ("The operator " <> operatorSign op <> " is declared twice: an operator has one infix line in a program.")
                                 & withBlurb ("The other line is at " <> T.pack (show (fixityPos other)) <> ".")
                                 & OuroError (fixityPos l))
        []              -> Right ()

    ownOperator l = case filter (`Map.notMember` (m ^. functionRegistry)) (fixityOperators l) of
        op : _ -> Left (lexicalError ("The infix line declares " <> operatorSign op <> ", which this module does not define.")
                        & withBlurb "A module declares the order of its own operators only; its edges may name any operator in scope."
                        & OuroError (fixityPos l))
        []     -> Right ()

    oneWay (a, b)
        | tighterIn allLines a b && tighterIn allLines b a
            = Left (lexicalError (operatorSign a <> " and " <> operatorSign b <> " are each declared tighter than the other.")
                    & withBlurb "Two infix lines order this pair both ways; one of them must give way."
                    & OuroError (maybe (initialPos "") fixityPos (lineOf allLines a)))
        | otherwise
            = Right ()
