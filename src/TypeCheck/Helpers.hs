-- | Shared typechecker tables and pure/TC utilities (no big AST walks).
module TypeCheck.Helpers (
  builtins,
  nullaryData,
  succNat,
  isConstructorName,
  buildDeclMap,
  requireCompatible,
  elabFunType,
  elabType,
  nestLets,
) where

import AST (Decl (..), Identifier, Program (..), FunctionTypeExpression (..), TypeExpr (..), PrimType (..))
import qualified TypedAST as TypedAST
import TypeCheck.Error (TypeError (..), ReservedNameKind (..))
import TypeCheck.Monad (TC, throwTC)
import Types (Nat (..))
import qualified Data.Map as Map
import Control.Monad (foldM)

-- Builtin signatures. The tag is Nothing for qinit and measure.
builtins :: Map.Map Identifier (FunctionTypeExpression, Maybe TypedAST.Builtin)
builtins = Map.fromList
  [ ("H", (TReversibleFunction qubit qubit, Just TypedAST.BH))
  , ("I", (TReversibleFunction qubit qubit, Just TypedAST.BI))
  , ("X", (TReversibleFunction qubit qubit, Just TypedAST.BX))
  , ("Y", (TReversibleFunction qubit qubit, Just TypedAST.BY))
  , ("Z", (TReversibleFunction qubit qubit, Just TypedAST.BZ))
  , ("S", (TReversibleFunction qubit qubit, Just TypedAST.BS))
  , ("T", (TReversibleFunction qubit qubit, Just TypedAST.BT))
  , ("CNOT", (TReversibleFunction (TVec qubit 2) (TVec qubit 2), Just TypedAST.BCNOT))
  , ("CX", (TReversibleFunction (TVec qubit 2) (TVec qubit 2), Just TypedAST.BCNOT))
  , ("meas", (TNonReversibleFunction qubit (TPrim TBit), Just TypedAST.BMeas))
  -- Sizes are filled in at the call
  , ("measure", (TNonReversibleFunction (TVec qubit 1) (TVec (TPrim TBit) 1), Nothing))
  , ("qinit", (TNonReversibleFunction (TPrim TNat) (TVec qubit 1), Nothing))
  , ("toffoli", (TReversibleFunction (TVec qubit 3) (TVec qubit 3), Just TypedAST.BToffoli))
  , ("CCX", (TReversibleFunction (TVec qubit 3) (TVec qubit 3), Just TypedAST.BToffoli))
  , ("CCNOT", (TReversibleFunction (TVec qubit 3) (TVec qubit 3), Just TypedAST.BToffoli))
  ]
  where
    qubit = TPrim TQubit

-- | Names that are nullary *data* at a fixed type.
nullaryData :: Map.Map Identifier (TypedAST.DataType, TypeExpr)
nullaryData = Map.fromList
  [ ("Zero", (TypedAST.LitNat Zero, TPrim TNat))
  ]

-- Unary Peano constructor (surface name Succ).
unaryConstructorNames :: [Identifier]
unaryConstructorNames = ["Succ"]

isConstructorName :: Identifier -> Bool
isConstructorName name =
  Map.member name nullaryData || name `elem` unaryConstructorNames

isBuiltinName :: Identifier -> Bool
isBuiltinName name =
  Map.member name builtins

-- Reject user declarations that collide with constructors or builtins.
validateDeclIdentifier :: Identifier -> TC ()
validateDeclIdentifier name
  | isConstructorName name =
      throwTC (ReservedNameError name ConstructorName)
  | isBuiltinName name =
      throwTC (ReservedNameError name BuiltinName)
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


succNat :: TypedAST.LeftExpr -> TC TypedAST.LeftExpr
succNat (TypedAST.PDataType (TypedAST.LitNat nat)) =
  pure (TypedAST.PDataType (TypedAST.LitNat (Succ nat)))
succNat _ =
  throwTC (FunctionArgumentTypeError "Peano successor must be a closed Nat (fold to LitNat)")

-- Types must match exactly, including vector length.
requireCompatible :: TypeExpr -> TypeExpr -> TC ()
requireCompatible expected actual
  | expected == actual =
      pure ()
  | otherwise =
      throwTC (TypeMismatchError expected actual)


-- Map surface prim types to TypedAST prim types.
elabPrimType :: PrimType -> TypedAST.PrimType
elabPrimType TNat = TypedAST.TNat
elabPrimType TBit = TypedAST.TBit
elabPrimType TQubit = TypedAST.TQubit

-- Map surface type expressions to TypedAST.
elabType :: TypeExpr -> TC TypedAST.TypeExpr
elabType (TPrim p) = pure (TypedAST.TPrim (elabPrimType p))
elabType (TVec t n)
  | n < 0 = throwTC (NegativeVectorSizeError n)
  | otherwise = TypedAST.TVec <$> elabType t <*> pure n
elabType (TTuple ts) = TypedAST.TTuple <$> mapM elabType ts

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



nestLets :: [(TypedAST.Pattern, TypedAST.Expr)] -> TypedAST.Expr -> TypedAST.Expr
nestLets [] body = body
nestLets (b : bs) body = TypedAST.ELetExpr b (nestLets bs body)