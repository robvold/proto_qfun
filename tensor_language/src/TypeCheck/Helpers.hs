-- | Shared typechecker tables and pure/TC utilities (no big AST walks).
module TypeCheck.Helpers (
  builtins,
  nullaryData,
  succNat,
  requireCompatible,
  compatibleType,
  intToNat,
  elabPrimType,
  elabType,
  elabFunType,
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

-- Fold a checked Nat argument into LitNat (S …). Peano stays LitNat only.
succNat :: TypedAST.LeftExpr -> TC TypedAST.LeftExpr
succNat (TypedAST.PDataType (TypedAST.LitNat nat)) =
  pure (TypedAST.PDataType (TypedAST.LitNat (S nat)))
succNat _ =
  throwTC (FunctionArgumentTypeError "Peano successor must be a closed Nat (fold to LitNat)")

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

-- Map surface prim types to TypedAST prim types.
elabPrimType :: PrimType -> TypedAST.PrimType
elabPrimType TProgram = TypedAST.TProgram
elabPrimType TNat = TypedAST.TNat
elabPrimType TBit = TypedAST.TBit
elabPrimType TQubit = TypedAST.TQubit

-- Map surface type expressions to TypedAST.
elabType :: TypeExpr -> TypedAST.TypeExpr
elabType (TPrim p) = TypedAST.TPrim (elabPrimType p)
elabType (TVec t n) = TypedAST.TVec (elabType t) n
elabType (TPolymorphicVec t) = TypedAST.TPolymorphicVec (elabType t)
elabType (TTuple ts) = TypedAST.TTuple (map elabType ts)

-- Map surface function types to TypedAST.
elabFunType :: FunctionTypeExpression -> TypedAST.FunctionTypeExpression
elabFunType (TNonReversibleFunctionNoArg t) =
  TypedAST.TNonReversibleFunctionNoArg (elabType t)
elabFunType (TNonReversibleFunction i o) =
  TypedAST.TNonReversibleFunction (elabType i) (elabType o)
elabFunType (TReversibleFunction i o) =
  TypedAST.TReversibleFunction (elabType i) (elabType o)
