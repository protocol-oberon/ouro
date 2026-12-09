
module Data.Ouro.Lisp.Canon
( Pass (..)
, canonical
, canonicalModule
, canonicalPattern
, passes
, patternPasses
, runPasses
) where

import           Data.Ouro.Lisp.Canon.Adjoin       (adjoinForms)
import           Data.Ouro.Lisp.Canon.Alternatives (alternatives)
import           Data.Ouro.Lisp.Canon.Bindings     (bindings)
import           Data.Ouro.Lisp.Canon.Connectives  (connectives)
import           Data.Ouro.Lisp.Canon.Context      (contexts)
import           Data.Ouro.Lisp.Canon.Guards       (guards)
import           Data.Ouro.Lisp.Canon.Infix        (infixForms)
import           Data.Ouro.Lisp.Canon.Placeholders (placeholders)
import           Data.Ouro.Lisp.Canon.Threading    (threading)
import           Data.Ouro.Lisp.Canon.Thru         (thru)
import           Data.Ouro.Lisp.Canon.Typing       (typing)
import           Data.Ouro.Lisp.Canon.With         (withForms)
import           Data.Ouro.Lisp.Module.Types       (Module, mapModuleExpr,
                                                    mapParamPatterns)
import qualified Data.Ouro.Lisp.Surface            as S
import           Data.Text                         (Text)


-- The passes.
--
-- Desugaring rewrites the surface tree into a smaller core, one rule per pass, in this order.
-- Each pass is a module of its own under Canon/, and walks the tree in one of the ways in
-- 'Canon.Traverse': top-down or bottom-up.
--
--    0. infix         top-down   <a op b> becomes (op a b), and a chain <a op b op c> threads
--                                a through its steps, (-> a (op b) (op c)), so every pass
--                                after it sees prefix forms only
--    1. placeholders  top-down   a call with '?' holes becomes a function of them
--    2. threading     top-down   (-> x step ...) threads x through its steps. A step with a
--                                hole is already a function (1), and a step is rewritten
--                                before 'adjoin' (7) and 'with' (8) are, so (-> x (with :k v))
--                                gives with x
--   2b. typing        top-down   (⊢ x p) becomes an Asserted node, and (∈ x p) (%in x p), the
--                                refinement p a name, never evaluated. After threading (2),
--                                so a chain <x ⊢ p ⊢ q> threaded is read, and after
--                                placeholders (1), so <? ∈ p> is a function whose body it reads
--    3. connectives   top-down   (and a b) and (or a b), and (all (a b c)) and (any (a b c))
--                                over an array written in place, become chains of cases on
--                                <a ⊢ boolean>, so an operand is only evaluated when it can
--                                decide the answer
--    4. bindings      top-down   '$name value' in a let becomes (%bind "name" value), before a
--                                value can expand into several elements (9)
--    5. guards        top-down   a case condition, (when c) or a guard ((lt 10) e), becomes a
--                                (%when c) head; a guard names the case's target, bound once,
--                                and alternatives (10) keep it
--    6. adjoin        bottom-up  (adjoin base item ...) becomes (%adjoin base addition ...),
--                                its attribute pairs grouped into records
--    7. with          bottom-up  (with base item ...) becomes ((inlay base) item ...)
--    8. contexts      bottom-up  ':context e' becomes the key ':@context e', first in its record,
--                                after with, so a context added by with is a record's pair
--    9. thru          bottom-up  (+ d (thru u)) becomes (shift/forward-through d u), - backward
--   10. alternatives  bottom-up  a case branch (("a" "b") e) becomes ("a" e) ("b" e)
--
-- A built-in function takes a fixed number of arguments, so nothing is unrolled: (+ a b c)
-- is an arity error, and many values are an array, (fold xs 0 +), (all (a b c)).
data Pass = Pass
    { passName :: Text
    , runPass  :: S.Expr -> S.Expr
    }

passes :: [Pass]
passes =
    [ Pass "infix"        infixForms
    , Pass "placeholders" placeholders
    , Pass "threading"    threading
    , Pass "typing"       typing
    , Pass "connectives"  connectives
    ] <> laterPasses


-- The passes a function's parameter patterns go through: infix, since a binder <x ⊢ p> is
-- written in a parameter list, and none of the four after it. A pattern asserts and asks
-- nothing, its binder being the parser's; its holes match values, so they are neither
-- placeholders nor threaded; and it is matched, so it holds no (and ...) or (or ...)
patternPasses :: [Pass]
patternPasses = Pass "infix" infixForms : laterPasses


-- The passes after the first five, which expressions and patterns share
laterPasses :: [Pass]
laterPasses =
    [ Pass "bindings"     bindings
    , Pass "guards"       guards
    , Pass "adjoin"       adjoinForms
    , Pass "with"         withForms
    , Pass "contexts"     contexts
    , Pass "thru"         thru
    , Pass "alternatives" alternatives
    ]


-- Runs the given passes, in order
runPasses :: [Pass] -> S.Expr -> S.Expr
runPasses ps expr = foldl (\e p -> runPass p e) expr ps

-- Runs every pass
canonical :: S.Expr -> S.Expr
canonical = runPasses passes

-- Runs the passes for a parameter pattern
canonicalPattern :: S.Expr -> S.Expr
canonicalPattern = runPasses patternPasses

-- Desugars a module: every function's body and every graph, and every function's parameter patterns
canonicalModule :: Module -> Module
canonicalModule = mapModuleExpr canonical . mapParamPatterns canonicalPattern
