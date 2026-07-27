-- | AST → TypedAST elaboration (resolve names, lits, apps; Peano → LitNat).
module TypeCheck.Elaborate (
  elabPrimType,
  elabType,
  elabFunType,
) where

import qualified AST as AST
import qualified TypedAST as TypedAST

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
