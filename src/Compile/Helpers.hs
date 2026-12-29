-- | Pure placement helpers for full-width HQP operators (same idea as HQP RepeaterProtocol).
module Compile.Helpers (
  at1,
  cxAt,
  ccxAt,
  controlled,
  embed,
  invertPerm,
  inputType,
) where

import Data.List (sortOn)
import HQP.QOp.Syntax (QOp (..), (>:), (⊗))
import qualified TypedAST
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
          else Permute wireOrder >: gate >: Permute (invertPerm wireOrder)

-- | Place a local operator on argument positions @v@ in a register of size @n@.
embed :: RegisterWidth -> [Position] -> QOp -> QOp
embed n v u =
  let perm = v ++ [i | i <- [0 .. n - 1], i `notElem` v]
      m = length v
      gate = if m == n then u else u ⊗ Id (n - m) -- Padding
   in if perm == [0 .. n - 1]
        then gate
        else Permute perm >: gate >: Permute (invertPerm perm)


-- | Inverts a permutation
invertPerm :: [Int] -> [Int]
invertPerm orgPerm = map snd $ sortOn fst [(k, i) | (i, k) <- zip [0 ..] orgPerm]


inputType :: TypedAST.FunctionTypeExpression -> Maybe TypedAST.TypeExpr
inputType (TypedAST.TNonReversibleFunctionNoArg _) = Nothing
inputType (TypedAST.TNonReversibleFunction input _) = Just input
inputType (TypedAST.TReversibleFunction input _) = Just input