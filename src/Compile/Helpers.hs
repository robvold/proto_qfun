-- | Pure placement helpers for full-width HQP operators (same idea as HQP RepeaterProtocol).
module Compile.Helpers (
  at1,
  cxAt,
  ccxAt,
  controlled,
  invertPerm,
) where

import Data.List (sortOn)
import HQP.QOp.Syntax (QOp (..), (>:), (⊗))
-- import Compile.Error (CompileError (..))


type RegisterWidth = Int
type Position = Int
type Target = Int
type Control = Int

-- | Insert a single qubit gate at position @i@ in a register of size @n@.
at1 :: RegisterWidth -> Position -> QOp -> QOp
at1 n i g = Id i ⊗ g ⊗ Id (n - i - 1)

-- | CNOT
cxAt :: RegisterWidth -> Control -> Target -> QOp
cxAt n c t = controlled n [c] X [t]

-- | Toffoli (CCX)
ccxAt :: RegisterWidth -> Control -> Control -> Target -> QOp
ccxAt n c1 c2 t = controlled n [c1, c2] X [t]

controlled :: RegisterWidth -> [Control] -> QOp -> [Target] -> QOp
controlled n ctrls op targets =
  let wireOrder = ctrls ++ targets ++ [i | i <- [0 .. n-1], notElem i ctrls, notElem i targets]
      gate = (foldr (\_ -> C) op ctrls) ⊗ Id (n - length ctrls - length targets)
    in if wireOrder == [0 .. n-1]
          then gate
          else Permute (invertPerm wireOrder) >: gate >: Permute wireOrder


-- | Inverts a permutation
invertPerm :: [Int] -> [Int]
invertPerm orgPerm = map snd $ sortOn fst [(k, i) | (i, k) <- zip [0 ..] orgPerm]
