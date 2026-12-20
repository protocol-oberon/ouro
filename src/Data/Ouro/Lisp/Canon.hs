
module Data.Ouro.Lisp.Canon
( Pass (..)
, canonical
, canonicalModule
, passes
, runPasses
) where

import           Data.Ouro.Lisp.Canon.Adjoin       (adjoinForms)
import           Data.Ouro.Lisp.Canon.Bindings     (bindings)
import           Data.Ouro.Lisp.Canon.Connectives  (connectives)
import           Data.Ouro.Lisp.Canon.Guards       (guards)
import           Data.Ouro.Lisp.Canon.Infix        (infixForms)
import           Data.Ouro.Lisp.Canon.Threading    (threading)
import           Data.Ouro.Lisp.Canon.Thru         (thru)
import           Data.Ouro.Lisp.Canon.Typing       (typing)
import           Data.Ouro.Lisp.Canon.With         (withForms)
import           Data.Ouro.Lisp.Module.Types       (Module, mapModuleExpr)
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
--    2. threading     top-down   (-> x step ...) threads x through its steps. A step is
--                                rewritten before 'adjoin' (6) and 'with' (7) are, so
--                                (-> x (with :k v)) gives with x
--   2b. typing        top-down   (⊢ x p) becomes an Asserted node, and (∈ x p) (%in x p), the
--                                refinement p a name, never evaluated. After threading (2),
--                                so a chain <x ⊢ p ⊢ q> threaded is read
--    3. connectives   top-down   (and a b) and (or a b), and (all (a b c)) and (any (a b c))
--                                over an array written in place, become chains of cases on
--                                <a ⊢ boolean>, so an operand is only evaluated when it can
--                                decide the answer
--    4. bindings      top-down   '$name value' in a let becomes (%bind "name" value)
--    5. guards        top-down   a case condition, (when c) or a guard ((lt 10) e), becomes a
--                                (%when c) head; a guard names the case's target, bound once
--    6. adjoin        bottom-up  (adjoin base item ...) becomes (%adjoin base addition ...),
--                                its attribute pairs grouped into records
--    7. with          bottom-up  (with base item ...) becomes ((inlay base) item ...)
--    8. thru          bottom-up  (+ d (thru u)) becomes (shift/forward-through d u), - backward
--
-- A record's context is no pass's: ':context e' is the key "context", as any other.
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
    , Pass "threading"    threading
    , Pass "typing"       typing
    , Pass "connectives"  connectives
    , Pass "bindings"     bindings
    , Pass "guards"       guards
    , Pass "adjoin"       adjoinForms
    , Pass "with"         withForms
    , Pass "thru"         thru
    ]


-- Runs the given passes, in order
runPasses :: [Pass] -> S.Expr -> S.Expr
runPasses ps expr = foldl (\e p -> runPass p e) expr ps

-- Runs every pass
canonical :: S.Expr -> S.Expr
canonical = runPasses passes

-- Desugars a module: every function's body and every graph
canonicalModule :: Module -> Module
canonicalModule = mapModuleExpr canonical
