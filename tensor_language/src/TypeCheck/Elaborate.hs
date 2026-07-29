-- | AST → TypedAST elaboration (resolve names, lits, apps; Peano → LitNat).
module TypeCheck.Elaborate (
  elabPrimType,
  elabType,
  elabFunType,
  elabPattern,
  elabLeftPattern,
  elabExpr,
  elabLeftExprAsExpr,
) where

import qualified AST as AST
import qualified TypedAST as TypedAST
import TypeCheck.Check (builtins)
import TypeCheck.Monad (TCState (..), TC, TypeError (..), throwTC)
import Types (Bit (..), Nat (..))
import qualified Data.Map as Map
import Control.Monad.State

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


-- TODO: merge with elabLeftPattern if possible, or simplify.
-- Does not take a expected type.
-- Elaborate a surface expression.
elabExpr :: AST.Expr -> TC TypedAST.Expr
elabExpr (AST.ELeftExpr le) =
  elabLeftExprAsExpr le
-- Structural let: elab RHS, then pattern, then bind names for later bindings/body.
elabExpr (AST.ELet bindings body) = do
  bindings' <- mapM elabLetBinding bindings
  body' <- elabExpr body
  pure (TypedAST.ELetExpr bindings' body')
elabExpr (AST.ECase scrut arms) = do
  scrut' <- elabExpr scrut
  arms' <- mapM elabCaseArm arms
  pure (TypedAST.ECase scrut' arms')

-- One let binding: non-recursive (RHS does not see its own pattern vars).
elabLetBinding :: (AST.LeftExpr, AST.Expr) -> TC (TypedAST.Pattern, TypedAST.Expr)
elabLetBinding (pat, rhs) = do
  rhs' <- elabExpr rhs
  pat' <- elabLeftExprNested pat
  bindLeftVars pat'
  pure (TypedAST.PLeftExpr pat', rhs')

-- One case arm: bind pattern vars only for the arm body, then restore liveVar.
elabCaseArm :: (AST.LeftExpr, AST.Expr) -> TC (TypedAST.Pattern, TypedAST.Expr)
elabCaseArm (pat, body) = do
  saved <- gets liveVar
  pat' <- elabLeftExprNested pat
  bindLeftVars pat'
  body' <- elabExpr body
  modify (\s -> s { liveVar = saved }) -- Resets liveVar to the original state.
  pure (TypedAST.PLeftExpr pat', body')

-- Placeholder type for structurally bound names (Phase 3 assigns real types).
placeholderType :: AST.TypeExpr
placeholderType = AST.TPrim AST.TProgram


-- TODO: Move binding to checker in the future. 
-- Bind PVar names from an elaborated pattern into liveVar.
bindLeftVars :: TypedAST.LeftExpr -> TC ()
bindLeftVars (TypedAST.PVar name) = do
  lives <- gets liveVar
  case Map.lookup name lives of
    Just _ ->
      throwTC (DuplicateIdentifierError ("variable already live: " ++ name))
    Nothing ->
      modify (\s -> s { liveVar = Map.insert name placeholderType (liveVar s) })
bindLeftVars TypedAST.PNil =
  pure ()
bindLeftVars (TypedAST.PCons p ps) =
  bindLeftVars p >> bindLeftVars ps
bindLeftVars (TypedAST.PTuple ps) =
  mapM_ bindLeftVars ps
bindLeftVars (TypedAST.PDataType _) =
  pure ()

-- Elaborate a LeftExpr in expression position (may become an app).
elabLeftExprAsExpr :: AST.LeftExpr -> TC TypedAST.Expr
-- Name: live var | Peano Z | nullary function | unbound.
elabLeftExprAsExpr (AST.PName name) = do -- TODO: Check if this runs after checker.
  lives <- gets liveVar
  decls <- gets declerations
  case Map.lookup name lives of
    Just _ ->
      pure (TypedAST.ELeftExpr (TypedAST.PVar name))
    Nothing
      -- Bare Z is Peano zero; the Pauli-Z gate is always applied (PApply).
      | name == "Z" ->
          pure (TypedAST.ELeftExpr (TypedAST.PDataType (TypedAST.LitNat Z)))
      | Map.member name decls || Map.member name builtins ->
          pure (TypedAST.EAppFunctionNoArg name)
      | otherwise ->
          throwTC (FunctionArgumentTypeError ("unbound identifier: " ++ name))
-- Peano successor: fold closed S … Z into LitNat.
elabLeftExprAsExpr (AST.PApply "S" arg) = do
  arg' <- elabLeftExprNested arg
  case arg' of
    TypedAST.PDataType (TypedAST.LitNat nat) ->
      pure (TypedAST.ELeftExpr (TypedAST.PDataType (TypedAST.LitNat (S nat))))
    _ ->
      throwTC (FunctionArgumentTypeError "Peano successor must be a closed Nat (fold to LitNat)")
-- Function application.
elabLeftExprAsExpr (AST.PApply f arg) =
  TypedAST.EAppFunction f <$> elabLeftExprAsExpr arg
-- Lists, tuples, literals, nil: stay as ELeftExpr.
elabLeftExprAsExpr le =
  TypedAST.ELeftExpr <$> elabLeftExprNested le

-- Elaborate a LeftExpr that must remain a TypedAST LeftExpr (list/tuple elements, Peano args).
elabLeftExprNested :: AST.LeftExpr -> TC TypedAST.LeftExpr
elabLeftExprNested (AST.PName "Z") =
  pure (TypedAST.PDataType (TypedAST.LitNat Z))
elabLeftExprNested (AST.PName name) =
  pure (TypedAST.PVar name)
elabLeftExprNested AST.PNil =
  pure TypedAST.PNil
elabLeftExprNested (AST.PCons p ps) = do
  p' <- elabLeftExprNested p
  ps' <- elabLeftExprNested ps
  pure (TypedAST.PCons p' ps')
elabLeftExprNested (AST.PTuple es) =
  TypedAST.PTuple <$> mapM elabLeftExprNested es
-- Lit heuristic without expected type: always LitNat.
elabLeftExprNested (AST.PLitUnresolved n)
  | n >= 0 =
      pure (TypedAST.PDataType (TypedAST.LitNat (intToNat n)))
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
elabLeftExprNested (AST.PApply "S" arg) = do
  arg' <- elabLeftExprNested arg
  case arg' of
    TypedAST.PDataType (TypedAST.LitNat nat) ->
      pure (TypedAST.PDataType (TypedAST.LitNat (S nat)))
    _ ->
      throwTC (FunctionArgumentTypeError "Peano successor must be a closed Nat (fold to LitNat)")
elabLeftExprNested (AST.PApply _ _) =
  throwTC (FunctionArgumentTypeError "function application not allowed inside list/tuple left-expr")

-- Convert a non-negative Integer to Peano Nat.
intToNat :: Integer -> Nat
intToNat 0 = Z
intToNat n = S (intToNat (n - 1))
