-- | Shared typechecker tables and pure/TC utilities (no big AST walks).
module TypeCheck.Helpers (
  builtins,
  nullaryData,
  succNat,
  isConstructorName,
  buildDeclMap,
  requireCompatible,
  elabFunType,
) where

import AST (Decl (..), Identifier, Program (..), FunctionTypeExpression (..), TypeExpr (..), PrimType (..))
import qualified TypedAST as TypedAST
import TypeCheck.Error (TypeError (..), ReservedNameKind (..))
import TypeCheck.Monad (TC, throwTC)
import Types (Nat (..))
import qualified Data.Map as Map
import Control.Monad (foldM)

-- Builtin signatures.
builtins :: Map.Map Identifier FunctionTypeExpression
builtins = Map.fromList
  [ ("H", TReversibleFunction qubit qubit)
  , ("I", TReversibleFunction qubit qubit)
  , ("X", TReversibleFunction qubit qubit)
  , ("Y", TReversibleFunction qubit qubit)
  , ("Z", TReversibleFunction qubit qubit)
  , ("S", TReversibleFunction qubit qubit)
  , ("T", TReversibleFunction qubit qubit)
  , ("CNOT", TReversibleFunction (TVec qubit 2) (TVec qubit 2))
  , ("CX", TReversibleFunction (TVec qubit 2) (TVec qubit 2))
  , ("meas", TNonReversibleFunction qubit (TPrim TBit))
  , ("measure", TNonReversibleFunction (TPolymorphicVec qubit) (TPolymorphicVec (TPrim TBit)))
  , ("qinit", TNonReversibleFunction (TPrim TNat) (TPolymorphicVec qubit))
  , ("toffoli", TReversibleFunction (TVec qubit 3) (TVec qubit 3))
  , ("CCX", TReversibleFunction (TVec qubit 3) (TVec qubit 3))
  , ("CCNOT", TReversibleFunction (TVec qubit 3) (TVec qubit 3))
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

-- Exact match, or sized <-> polymorphic vector with the same element type.
-- TVec e n should never accept TPolymorphicVec — length must be known at the call site, but this is a temporary fix.
requireCompatible :: TypeExpr -> TypeExpr -> TC ()
requireCompatible expected actual
  | compatibleType expected actual =
      pure ()
  | otherwise =
      throwTC (TypeMismatchError expected actual)

compatibleType :: TypeExpr -> TypeExpr -> Bool
compatibleType expected actual
  | expected == actual =
      True
  | TVec e _ <- expected -- TODO: List is accepted as a fixed-sized vector. This is a temporary fix. 
  , TPolymorphicVec e' <- actual
  , e == e' =
      True
  | TPolymorphicVec e <- expected
  , TVec e' _ <- actual
  , e == e' =
      True
  | otherwise =
      False

-- Map surface prim types to TypedAST prim types.
elabPrimType :: PrimType -> TypedAST.PrimType
elabPrimType TProgram = TypedAST.TProgram
elabPrimType TNat = TypedAST.TNat
elabPrimType TBit = TypedAST.TBit
elabPrimType TQubit = TypedAST.TQubit

-- Map surface type expressions to TypedAST.
elabType :: TypeExpr -> TC TypedAST.TypeExpr
elabType (TPrim p) = pure (TypedAST.TPrim (elabPrimType p))
elabType (TVec t n)
  | n < 0 = throwTC (NegativeVectorSizeError n)
  | otherwise = TypedAST.TVec <$> elabType t <*> pure n
elabType (TPolymorphicVec t) = TypedAST.TPolymorphicVec <$> elabType t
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
