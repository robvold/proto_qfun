-- | Pure placement helpers for full-width HQP operators (same idea as HQP RepeaterProtocol).
module Compile.Helpers (
  buildDeclMap,
  at1,
  cxAt,
  cAt,
) where

import qualified Data.Map as Map
import HQP.QOp.Syntax (QOp (..), (>:), (⊗))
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
