-- | Pure placement helpers for full-width HQP operators (same idea as HQP RepeaterProtocol).
module Compile.Helpers (
  buildDeclMap,
  at1,
  cxAt,
  ccxAt,
  dsSelect,
  composeFull,
) where

import Data.List (sortOn)
import qualified Data.Map as Map
import HQP.QOp.Syntax (QOp (..), op_qubits, (>:), (⊗))
import Compile.Error (CompileError (..))
import Compile.Monad (DeclMap)
import qualified TypedAST as T

buildDeclMap :: T.Program -> DeclMap
buildDeclMap prog =
  Map.fromList [(T.declIdentifier d, d) | d <- T.programDecls prog]

-- TODO: Maybe make some type synonyms for the Ints?

-- | Insert a single qubit gate at absolute position @i@ in a register of size @n@.
at1 :: Int -> Int -> QOp -> QOp
at1 n i g = Id i ⊗ g ⊗ Id (n - i - 1)

-- | Controlled-X with absolute control @s@ and target @t@.
cxAt :: Int -> Int -> Int -> QOp
cxAt regSize ctrl target = cAt regSize X ctrl target

cAt :: Int -> QOp -> Int -> Int -> QOp
cAt n op s t
  | s < t = Id s ⊗ C (Id (t - s - 1) ⊗ op) ⊗ Id (n - t - 1)
  | s > t =
      let hh = at1 n s H >: at1 n t H
       in hh >: (Id t ⊗ C (op ⊗ Id (s - t - 1)) ⊗ Id (n - s - 1)) >: hh
  | otherwise = Id n

-- | Toffoli (CCX) with controls @c1@, @c2@ and target @t@.
ccxAt :: Int -> Int -> Int -> Int -> QOp
ccxAt n c1 c2 t =
  let others = [i | i <- [0 .. n - 1], i `notElem` [c1, c2, t]]
      ks = [c1, c2, t] ++ others
      ccx = C (C X) ⊗ Id (n - 3)
   in if ks == [0 .. n - 1]
        then ccx
        else Permute (invertPerm ks) >: ccx >: Permute ks -- Permute those wires to the front, apply @C (C X)@, permute back.

-- | Compose full-width gates in application order (first applied first).
composeFull :: Int -> [QOp] -> QOp
composeFull n [] = Id n
composeFull _ gs = foldl1 (>:) gs -- Left-to-right composition

-- | Nested DirectSum of full-width (@n@-qubit) arm unitaries, controls in list order.
-- Each table entry must be identity on the control wires.
dsSelect :: Int -> [Int] -> Map.Map [Bool] QOp -> Either CompileError QOp
dsSelect n ctrls table = do
  let k = length ctrls
      others = [i | i <- [0 .. n - 1], i `notElem` ctrls]
      ks = ctrls ++ others
      toLocal u =
        if ks == [0 .. n - 1]
          then u
          else Permute ks >: u >: Permute (invertPerm ks) -- Permute reorders the qubits in the register. You can view Permute as applying a sequence of swaps that rearrange wires/qubits to match the desired order.
      fromLocal t =
        if ks == [0 .. n - 1]
          then t
          else Permute (invertPerm ks) >: t >: Permute ks
  tree <- buildTree toLocal k []
  pure (fromLocal tree)
  where
    buildTree toLocal k prefix
      | length prefix == k = do
          let u = Map.findWithDefault (Id n) prefix table
          stripCtrls k (toLocal u)
      | otherwise = do
          a <- buildTree toLocal k (prefix ++ [False])
          b <- buildTree toLocal k (prefix ++ [True])
          unlessEqWidth a b
          pure (DirectSum a b)

unlessEqWidth :: QOp -> QOp -> Either CompileError ()
unlessEqWidth a b
  | op_qubits a == op_qubits b = Right ()
  | otherwise = Left (CompileBugError "DirectSum arms have different widths")

stripCtrls :: Int -> QOp -> Either CompileError QOp
stripCtrls 0 u = Right u
stripCtrls k u = stripCtrl u >>= stripCtrls (k - 1)

-- | Drop local qubit 0, which must be an identity factor.
stripCtrl :: QOp -> Either CompileError QOp
stripCtrl op = case op of
  Id n | n >= 1 -> Right (Id (n - 1))
  Tensor a b
    | op_qubits a == 0 -> stripCtrl b
    | op_qubits a == 1 && isId1 a -> Right b
    | op_qubits a > 1 -> Tensor <$> stripCtrl a <*> pure b
    | otherwise -> Left (InvalidCaseError "case arm unitary acts on a control bit")
  Compose a b -> Compose <$> stripCtrl a <*> stripCtrl b
  Adjoint a -> Adjoint <$> stripCtrl a
  _ -> Left (InvalidCaseError "case arm unitary acts on a control bit")

isId1 :: QOp -> Bool
isId1 (Id 1) = True
isId1 _ = False

-- | Inverts a permutation
invertPerm :: [Int] -> [Int]
invertPerm ks = map snd $ sortOn fst [(k, i) | (i, k) <- zip [0 ..] ks]
