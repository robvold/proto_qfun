-- | Pure placement helpers for full-width HQP operators (same idea as HQP RepeaterProtocol).
module Compile.Helpers (
  at1,
  cxAt,
  ccxAt,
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

-- -- | Compose full-width gates in application order (first applied first).
-- composeFull :: Int -> [QOp] -> QOp
-- composeFull n [] = Id n
-- composeFull _ gs = foldl1 (>:) gs -- Left-to-right composition

-- -- | DirectSum on these control wires, first wire outermost.
-- -- Move them to the front, drop them from each arm, nest one DirectSum per wire, move them back.
-- dsBits :: Int -> [Int] -> [([Bool], QOp)] -> Either CompileError QOp
-- dsBits n ctrls arms =
--   let wireOrder = ctrls ++ [i | i <- [0 .. n - 1], i `notElem` ctrls]
--       k = length ctrls
--   in place (invertPerm wireOrder) <$> tree k [] wireOrder
--   where
--     place perm op
--       | perm == [0 .. n - 1] = op
--       | otherwise = Permute perm >: op >: Permute (invertPerm perm)
--     leaf path order numCtrls = case [u | (q, u) <- arms, q == path] of
--       u : _ -> stripCtrls numCtrls (place order u)
--       [] -> Right (Id (n - numCtrls)) 
--     tree 0 path order = leaf path order 0
--     tree remaining path order 
--       = DirectSum 
--         <$> tree (remaining - 1) (path ++ [False]) order 
--         <*> tree (remaining - 1) (path ++ [True]) order
--     stripCtrls 0 u = Right u
--     stripCtrls i u = stripCtrl u >>= stripCtrls (i - 1)

-- -- | Drop local qubit 0, which must be an identity factor.
-- stripCtrl :: QOp -> Either CompileError QOp
-- stripCtrl op = case op of
--   Id n | n >= 1 -> Right (Id (n - 1))
--   Tensor a b
--     | op_qubits a == 0 -> stripCtrl b
--     | op_qubits a == 1 && isId1 a -> Right b
--     | op_qubits a > 1 -> Tensor <$> stripCtrl a <*> pure b
--     | otherwise -> Left (InvalidCaseError "case arm unitary acts on a control bit")
--   Compose a b -> Compose <$> stripCtrl a <*> stripCtrl b
--   Adjoint a -> Adjoint <$> stripCtrl a
--   _ -> Left (InvalidCaseError "case arm unitary acts on a control bit")
--   where 
--     isId1 (Id 1) = True
--     isId1 _ = False

-- | Inverts a permutation
invertPerm :: [Int] -> [Int]
invertPerm orgPerm = map snd $ sortOn fst [(k, i) | (i, k) <- zip [0 ..] orgPerm]
