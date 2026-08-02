-- | Shared typechecker tables and pure/TC utilities (no big AST walks).
module TypeCheck.Helpers (
  builtins,
  nullaryData,
  requireCompatible,
  compatibleType,
  intToNat,
) where

import AST (Identifier, FunctionTypeExpression (..), TypeExpr (..), PrimType (..))
import qualified TypedAST as TypedAST
import TypeCheck.Monad (TypeError (..), TC, throwTC)
import Types (Nat (..))
import qualified Data.Map as Map

-- Builtin signatures.
builtins :: Map.Map Identifier FunctionTypeExpression
builtins = Map.fromList
  [ ("H", TReversibleFunction qubit qubit)
  , ("I", TReversibleFunction qubit qubit)
  , ("X", TReversibleFunction qubit qubit)
  , ("Z", TReversibleFunction qubit qubit)
  , ("CNOT", TReversibleFunction (TVec qubit 2) (TVec qubit 2))
  , ("meas", TNonReversibleFunction qubit (TPrim TBit))
  , ("measure", TNonReversibleFunction (TPolymorphicVec qubit) (TPolymorphicVec (TPrim TBit)))
  , ("qinit", TNonReversibleFunction (TPrim TNat) (TPolymorphicVec qubit))
  ]
  where
    qubit = TPrim TQubit

-- Names that are nullary *data* at a fixed type (not functions, not vars).
-- Look up after liveVar miss and before function lookup.
-- Pauli Z gate stays a function only via PApply / builtins, never as bare PName data.
nullaryData :: Map.Map Identifier (TypedAST.DataType, TypeExpr)
nullaryData = Map.fromList
  [ ("Z", (TypedAST.LitNat Z, TPrim TNat))
  ]

-- Exact match, or sized <-> polymorphic vector with the same element type.
requireCompatible :: TypeExpr -> TypeExpr -> TC ()
requireCompatible expected actual
  | compatibleType expected actual =
      pure ()
  | otherwise =
      throwTC
        ( FunctionArgumentTypeError
            ("type mismatch: expected " ++ show expected ++ ", got " ++ show actual)
        )

compatibleType :: TypeExpr -> TypeExpr -> Bool
compatibleType expected actual
  | expected == actual =
      True
  | TVec e _ <- expected
  , TPolymorphicVec e' <- actual
  , e == e' =
      True
  | TPolymorphicVec e <- expected
  , TVec e' _ <- actual
  , e == e' =
      True
  | otherwise =
      False

-- Convert a non-negative Integer to Peano Nat.
intToNat :: Integer -> Nat
intToNat 0 = Z
intToNat n = S (intToNat (n - 1))
