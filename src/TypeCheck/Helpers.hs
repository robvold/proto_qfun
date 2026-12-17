-- | Shared typechecker tables and pure/TC utilities (no big AST walks).
module TypeCheck.Helpers (
  isBuiltinName,
  buildDeclMap,
  requireCompatible,
  elabFunType,
  elabType,
  builtins,
) where

import AST (Decl (..), Identifier, Program (..), FunctionTypeExpression (..), TypeExpr (..), PrimType (..))
import qualified TypedAST as TypedAST
import TypeCheck.Error (TypeError (..))
import TypeCheck.Monad (TC, throwTC)
import qualified Data.Map as Map
import Control.Monad (foldM)


builtins :: Map.Map Identifier (FunctionTypeExpression, TypedAST.Builtin)
builtins = Map.fromList
  [ ("H", (TReversibleFunction qubit qubit, TypedAST.BH))
  , ("I", (TReversibleFunction qubit qubit, TypedAST.BI))
  , ("X", (TReversibleFunction qubit qubit, TypedAST.BX))
  , ("Y", (TReversibleFunction qubit qubit, TypedAST.BY))
  , ("Z", (TReversibleFunction qubit qubit, TypedAST.BZ))
  , ("S", (TReversibleFunction qubit qubit, TypedAST.BS))
  , ("T", (TReversibleFunction qubit qubit, TypedAST.BT))
  , ("CNOT", (TReversibleFunction (TVec qubit 2) (TVec qubit 2), TypedAST.BCNOT))
  , ("CX", (TReversibleFunction (TVec qubit 2) (TVec qubit 2), TypedAST.BCNOT))
  , ("meas", (TNonReversibleFunction qubit (TPrim TBit), TypedAST.BMeas))
  -- Measure is special: its size is filled in at the call
  , ("measure", (TNonReversibleFunction (TVec qubit 1) (TVec (TPrim TBit) 1), TypedAST.BMeasure))
  , ("toffoli", (TReversibleFunction (TVec qubit 3) (TVec qubit 3), TypedAST.BToffoli))
  , ("CCX", (TReversibleFunction (TVec qubit 3) (TVec qubit 3), TypedAST.BToffoli))
  , ("CCNOT", (TReversibleFunction (TVec qubit 3) (TVec qubit 3), TypedAST.BToffoli))
  , ("not", (TReversibleFunction (TPrim TBit) (TPrim TBit), TypedAST.BNot))
  ]
  where
    qubit = TPrim TQubit


isBuiltinName :: Identifier -> Bool
isBuiltinName name = name == "qinit" || Map.member name builtins

-- Reject user declarations that collide with builtins.
validateDeclIdentifier :: Identifier -> TC ()
validateDeclIdentifier name
  | isBuiltinName name =
      throwTC (ReservedNameError name)
  | otherwise =
      pure ()

buildDeclMap :: Program -> TC (Map.Map Identifier FunctionTypeExpression)
buildDeclMap program =
  foldM insertDecl mempty (programDecls program)
  
insertDecl :: Map.Map Identifier FunctionTypeExpression -> Decl -> TC (Map.Map Identifier FunctionTypeExpression)
insertDecl declMap decl = do
  let name = declIdentifier decl
  validateDeclIdentifier name
  case Map.lookup name declMap of
    Just _ ->
      throwTC (DuplicateIdentifierError ("duplicate declaration: " ++ name))
    Nothing ->
      pure (Map.insert name (declType decl) declMap)


-- Types must match exactly, including vector length.
requireCompatible :: TypeExpr -> TypeExpr -> TC ()
requireCompatible expected actual
  | expected == actual =
      pure ()
  | otherwise =
      throwTC (TypeMismatchError expected actual)


--------------------------------------------------------------------------------
-- Elaborate types from surface AST to TypedAST
--------------------------------------------------------------------------------

-- Map surface type expressions to TypedAST.
elabType :: TypeExpr -> TC TypedAST.TypeExpr
elabType (TPrim p) = pure (TypedAST.TPrim (elabPrimType p))
elabType (TVec t n) = TypedAST.TVec <$> elabType t <*> pure n
elabType (TTuple ts) = TypedAST.TTuple <$> mapM elabType ts

-- Map surface prim types to TypedAST prim types.
elabPrimType :: PrimType -> TypedAST.PrimType
elabPrimType TBit = TypedAST.TBit
elabPrimType TQubit = TypedAST.TQubit

-- Map surface function types to TypedAST.
elabFunType :: FunctionTypeExpression -> TC TypedAST.FunctionTypeExpression
elabFunType (TNonReversibleFunctionNoArg t) =
  TypedAST.TNonReversibleFunctionNoArg <$> elabType t
elabFunType (TNonReversibleFunction i o) = do
  i' <- elabType i
  o' <- elabType o
  pure (TypedAST.TNonReversibleFunction i' o')
elabFunType (TReversibleFunction i o) = do
  i' <- elabType i
  o' <- elabType o
  pure (TypedAST.TReversibleFunction i' o')