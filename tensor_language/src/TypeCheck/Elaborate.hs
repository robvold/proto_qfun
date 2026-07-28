-- | AST → TypedAST elaboration (resolve names, lits, apps; Peano → LitNat).
module TypeCheck.Elaborate (
  elabPrimType,
  elabType,
  elabFunType,
  elabPattern,
  elabLeftPattern,
) where

import qualified AST as AST
import qualified TypedAST as TypedAST
import TypeCheck.Monad (TC, TypeError (..), throwTC)
import Types (Bit (..), Nat (..))

-- Map surface prim types to TypedAST prim types.
elabPrimType :: AST.PrimType -> TypedAST.PrimType
elabPrimType AST.TProgram = TypedAST.TProgram
elabPrimType AST.TNat = TypedAST.TNat
elabPrimType AST.TBit = TypedAST.TBit
elabPrimType AST.TQubit = TypedAST.TQubit

-- Map surface type expressions to TypedAST.
elabType :: AST.TypeExpr -> TypedAST.TypeExpr
elabType (AST.TPrim p) = TypedAST.TPrim (elabPrimType p)
elabType (AST.TVec t n) = TypedAST.TVec (elabType t) n
elabType (AST.TPolymorphicVec t) = TypedAST.TPolymorphicVec (elabType t)
elabType (AST.TTuple ts) = TypedAST.TTuple (map elabType ts)

-- Map surface function types to TypedAST.
elabFunType :: AST.FunctionTypeExpression -> TypedAST.FunctionTypeExpression
elabFunType (AST.TNonReversibleFunctionNoArg t) =
  TypedAST.TNonReversibleFunctionNoArg (elabType t)
elabFunType (AST.TNonReversibleFunction i o) =
  TypedAST.TNonReversibleFunction (elabType i) (elabType o)
elabFunType (AST.TReversibleFunction i o) =
  TypedAST.TReversibleFunction (elabType i) (elabType o)

-- Elaborate a clause/case pattern against an expected input type (Nothing = nullary).
elabPattern :: Maybe AST.TypeExpr -> AST.Pattern -> TC TypedAST.Pattern
elabPattern Nothing AST.PNoArg =
  pure TypedAST.PNoArg
elabPattern Nothing _ =
  throwTC (FunctionArgumentTypeError "nullary function must use a no-argument pattern")
elabPattern (Just _) AST.PNoArg =
  throwTC (FunctionArgumentTypeError "function with an input type cannot use a no-argument pattern")
elabPattern (Just expectedType) (AST.PLeftExpr le) =
  TypedAST.PLeftExpr <$> elabLeftPattern expectedType le


--TODO: Remove non-reachable cases if checker is done first.
  -- I believe the checker will run first.
-- Elaborate a LeftExpr pattern against a concrete expected type.
elabLeftPattern :: AST.TypeExpr -> AST.LeftExpr -> TC TypedAST.LeftExpr
-- Peano zero at Nat → LitNat Z.
elabLeftPattern (AST.TPrim AST.TNat) (AST.PName "Z") =
  pure (TypedAST.PDataType (TypedAST.LitNat Z))
-- Variable binding at any type.
elabLeftPattern _ (AST.PName name) =
  pure (TypedAST.PVar name)
-- Tuple patterns.
elabLeftPattern (AST.TTuple tys) (AST.PTuple pats)
  | length tys == length pats =
      TypedAST.PTuple <$> mapM (uncurry elabLeftPattern) (zip tys pats)
  | otherwise =
      throwTC (FunctionArgumentTypeError "tuple pattern has wrong arity")
elabLeftPattern (AST.TTuple _) _ =
  throwTC (FunctionArgumentTypeError "expected a tuple pattern")
elabLeftPattern _ (AST.PTuple _) =
  throwTC (FunctionArgumentTypeError "tuple pattern used at non-tuple type")
-- Sized vectors: list patterns against TVec length (n / n-1).
elabLeftPattern (AST.TVec _ 0) AST.PNil =
  pure TypedAST.PNil
elabLeftPattern (AST.TVec _ _) AST.PNil =
  throwTC (FunctionArgumentTypeError "empty list pattern has wrong length for vector type")
elabLeftPattern (AST.TVec elemTy n) (AST.PCons p ps)
  | n > 0 = do
      p' <- elabLeftPattern elemTy p
      ps' <- elabLeftPattern (AST.TVec elemTy (n - 1)) ps
      pure (TypedAST.PCons p' ps')
  | otherwise =
      throwTC (FunctionArgumentTypeError "cons pattern has wrong length for vector type")
elabLeftPattern (AST.TVec _ _) _ =
  throwTC (FunctionArgumentTypeError "expected a list pattern for vector type")
-- Polymorphic vectors: open length; tail stays polymorphic.
elabLeftPattern (AST.TPolymorphicVec _) AST.PNil =
  pure TypedAST.PNil
elabLeftPattern (AST.TPolymorphicVec elemTy) (AST.PCons p ps) = do
  p' <- elabLeftPattern elemTy p
  ps' <- elabLeftPattern (AST.TPolymorphicVec elemTy) ps
  pure (TypedAST.PCons p' ps')
elabLeftPattern (AST.TPolymorphicVec _) _ =
  throwTC (FunctionArgumentTypeError "expected a list pattern for polymorphic vector type")
-- List patterns at non-vector types.
elabLeftPattern _ (AST.PCons _ _) =
  throwTC (FunctionArgumentTypeError "list pattern used at non-vector type")
elabLeftPattern _ AST.PNil =
  throwTC (FunctionArgumentTypeError "list pattern used at non-vector type")
-- Numeric literals at Nat / Bit.
elabLeftPattern (AST.TPrim AST.TNat) (AST.PLitUnresolved n)
  | n >= 0 =
      pure (TypedAST.PDataType (TypedAST.LitNat (intToNat n)))
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
elabLeftPattern (AST.TPrim AST.TBit) (AST.PLitUnresolved n)
  | n == 0 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit False)))
  | n == 1 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit True)))
  | otherwise =
      throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
elabLeftPattern _ (AST.PLitUnresolved _) =
  throwTC (FunctionArgumentTypeError "literal pattern at incompatible type")
-- Peano successor at Nat: fold closed S … Z into LitNat.
elabLeftPattern (AST.TPrim AST.TNat) (AST.PApply "S" arg) = do
  arg' <- elabLeftPattern (AST.TPrim AST.TNat) arg
  case arg' of
    TypedAST.PDataType (TypedAST.LitNat nat) ->
      pure (TypedAST.PDataType (TypedAST.LitNat (S nat)))
    _ ->
      throwTC (FunctionArgumentTypeError "Peano successor in patterns must be a closed Nat (fold to LitNat)")
-- Function application is not allowed in patterns.
elabLeftPattern _ (AST.PApply _ _) =
  throwTC (FunctionArgumentTypeError "function application not allowed in patterns")

-- Convert a non-negative Integer to Peano Nat.
intToNat :: Integer -> Nat
intToNat 0 = Z
intToNat n = S (intToNat (n - 1))
