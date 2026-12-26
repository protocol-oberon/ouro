-- Refinements: Ouro's second layer.
--
-- Layer 0 is data, JSON with parentheses, and the procedures that build it (Data.Ouro.Lisp).
-- Layer 1 is the sets over layer 0's values: which value is in which set, and why. A type is a
-- refinement by its name or one built from refinements with ∪ ∩ ∖, (array p) and
-- (record :k p …); a requirement is a type in a role, an argument, a result or an assertion;
-- and checking decides a value's membership, the evaluator running only a refinement defined
-- in Ouro, through the one call the checker is given.
module Language.Ouroboros.Internal.Types
    ( -- * Types
      module Language.Ouroboros.Internal.Core.Type
      -- * Requirements
    , module Language.Ouroboros.Internal.Core.Requirement
      -- * What a value is
    , module Language.Ouroboros.Internal.Types.Builtin
      -- * Checking
    , module Language.Ouroboros.Internal.Eval.Check
      -- * The lattice of types: what is decided from what is written
    , module Language.Ouroboros.Internal.Types.Lattice
    ) where

import           Language.Ouroboros.Internal.Core.Requirement
import           Language.Ouroboros.Internal.Core.Type
import           Language.Ouroboros.Internal.Eval.Check
import           Language.Ouroboros.Internal.Types.Builtin
import           Language.Ouroboros.Internal.Types.Lattice
