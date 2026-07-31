module TypeCheck.Check (
  checkDecl,
  builtins,
  declOutputType,
  isReversible,
  lookupFunction,
) where

import AST (Decl (..), FunClause (..), Identifier, FunctionTypeExpression (..), TypeExpr (..), PrimType (..), Pattern (..), LeftExpr (..))
import TypeCheck.Monad (TCState (..), TypeError (..), TC, throwTC)
import qualified Data.Map as Map
import Control.Monad.State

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

-- "given a decl, run in the current TC context, where the declerations are already added to the state, and return the decl"
checkDecl :: Decl -> TC Decl
checkDecl decl = do
  _ <- mapM (checkFunClause (declInputType (declType decl))) (declClauses decl)
  pure decl


checkFunClause :: Maybe TypeExpr -> FunClause -> TC FunClause
checkFunClause inputType clause = do
  resetLiveState
  bindPattern inputType (clauseParams clause) -- Here the input is stored in the liveVar map
  -- later: check clauseRhs for linearity / types using liveVar
  pure clause

declInputType :: FunctionTypeExpression -> Maybe TypeExpr
declInputType (TNonReversibleFunctionNoArg _) = Nothing
declInputType (TNonReversibleFunction input _) = Just input
declInputType (TReversibleFunction input _) = Just input

declOutputType :: FunctionTypeExpression -> TypeExpr
declOutputType (TNonReversibleFunctionNoArg output) = output
declOutputType (TNonReversibleFunction _ output) = output
declOutputType (TReversibleFunction _ output) = output

-- True for <-> functions; false for -> / nullary non-reversible.
isReversible :: FunctionTypeExpression -> Bool
isReversible (TReversibleFunction _ _) = True
isReversible _ = False

-- Look up a user decl or builtin function signature.
lookupFunction :: Identifier -> TC (Maybe FunctionTypeExpression)
lookupFunction name = do
  decls <- gets declerations
  case Map.lookup name decls of
    Just ty -> pure (Just ty)
    Nothing -> pure (Map.lookup name builtins)

addLiveVar :: Identifier -> TypeExpr -> TC ()
addLiveVar name ty = do
  lives <- gets liveVar
  decls <- gets declerations
  case (Map.lookup name lives, Map.lookup name decls, Map.lookup name builtins) of
    (Just _, _, _) -> throwTC (DuplicateIdentifierError ("variable already live: " ++ name))
    (_, Just _, _) -> throwTC (DuplicateIdentifierError ("variable name same as function name: " ++ name))
    (_, _, Just _) -> throwTC (DuplicateIdentifierError ("variable name same as builtin function name: " ++ name))
    (Nothing, Nothing, Nothing) -> modify (\s -> s { liveVar = Map.insert name ty (liveVar s) })

-- Resets state. Used after each function clause is checked.
resetLiveState :: TC ()
resetLiveState =
  modify (\s -> s { liveVar = mempty, killedVar = [] })


-- Match clause pattern against the function's input type (Nothing = nullary).
bindPattern :: Maybe TypeExpr -> Pattern -> TC ()
bindPattern Nothing PNoArg =
  pure ()
bindPattern Nothing _ =
  throwTC (FunctionArgumentTypeError "nullary function must use a no-argument pattern")
bindPattern (Just _) PNoArg =
  throwTC (FunctionArgumentTypeError "function with an input type cannot use a no-argument pattern")
bindPattern (Just expectedType) pat =
  bindTypePattern expectedType pat

-- Strip outer Pattern and match against a concrete type.
bindTypePattern :: TypeExpr -> Pattern -> TC ()
bindTypePattern expectedType (PLeftExpr le) =
  bindLeftPattern expectedType le
bindTypePattern _ PNoArg =
  throwTC (FunctionArgumentTypeError "unexpected no-argument pattern")

-- Match a LeftExpr pattern against a concrete type.
bindLeftPattern :: TypeExpr -> LeftExpr -> TC ()
-- Peano zero at Nat (surface constructor; not a live binding).
bindLeftPattern (TPrim TNat) (PName "Z") =
  pure ()
-- Any type can be bound to a single variable (Qubit, Bit, Nat, tuple, ...).
bindLeftPattern expectedType (PName name) =
  addLiveVar name expectedType
-- Tuple: one argument that is a tuple of sub-patterns.
bindLeftPattern (TTuple tys) (PTuple pats)
  | length tys == length pats =
      mapM_ (uncurry bindLeftPattern) (zip tys pats) -- uncurry lets bindLeftPattern (which takes two arguments) be used with each (ty, pat) pair from zip tys pats.
  | otherwise =
      throwTC (FunctionArgumentTypeError "tuple pattern has wrong arity")
bindLeftPattern (TTuple _) _ =
  throwTC (FunctionArgumentTypeError "expected a tuple pattern")
bindLeftPattern _ (PTuple _) =
  throwTC (FunctionArgumentTypeError "tuple pattern used at non-tuple type")
-- Sized vectors: match list patterns against TVec length (n / n-1).
bindLeftPattern (TVec _ 0) PNil =
  pure ()
bindLeftPattern (TVec _ _) PNil =
  throwTC (FunctionArgumentTypeError "empty list pattern has wrong length for vector type")
bindLeftPattern (TVec elemTy n) (PCons p ps)
  | n > 0 = do
      bindLeftPattern elemTy p
      bindLeftPattern (TVec elemTy (n - 1)) ps
  | otherwise =
      throwTC (FunctionArgumentTypeError "cons pattern has wrong length for vector type")
bindLeftPattern (TVec _ _) _ =
  throwTC (FunctionArgumentTypeError "expected a list pattern for vector type")
-- Polymorphic vectors: open length (Qubit[]); tail stays polymorphic.
bindLeftPattern (TPolymorphicVec _) PNil =
  pure ()
bindLeftPattern (TPolymorphicVec elemTy) (PCons p ps) = 
  bindLeftPattern elemTy p >>
  bindLeftPattern (TPolymorphicVec elemTy) ps
bindLeftPattern (TPolymorphicVec _) _ =
  throwTC (FunctionArgumentTypeError "expected a list pattern for polymorphic vector type")
-- List patterns at non-vector types.
bindLeftPattern _ (PCons _ _) =
  throwTC (FunctionArgumentTypeError "list pattern used at non-vector type")
bindLeftPattern _ PNil =
  throwTC (FunctionArgumentTypeError "list pattern used at non-vector type")
bindLeftPattern (TPrim TNat) (PLitUnresolved n)
  | n >= 0 =
      pure ()   -- no live binding
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
bindLeftPattern (TPrim TBit) (PLitUnresolved n)
  | n == 0 || n == 1 =
      pure ()
  | otherwise =
      throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
bindLeftPattern _ (PLitUnresolved _) =
  throwTC (FunctionArgumentTypeError "literal pattern at incompatible type")
-- Peano successor at Nat (surface shape only; LitNat fold is Phase 2).
bindLeftPattern (TPrim TNat) (PApply "S" arg) =
  bindLeftPattern (TPrim TNat) arg
-- Function application is not allowed in patterns.
bindLeftPattern _ (PApply _ _) =
  throwTC (FunctionArgumentTypeError "function application not allowed in patterns")
-----------------
-- Old code:
-----------------

-- checkDecl :: Decl -> Either TypeError Decl
-- checkDecl decl = do
--     -- check signature matching input
--     maybe (pure ()) Left (signatureMatch decl)
--     -- what to do with signature? Should I save it in some state?
--     -- check linear use of input parameters and live/killed variables
--     let rev = isReversible (declType decl)
--     case rev of
--         True -> checkReversibleDecl decl
--         False -> checkNonReversibleDecl decl
--     -- run two different functions depending on if the function is reversible or not
--     -- remember to check that call to non-reversible functions are only made in non-reversible functions! Need to check this!
--     --checkFunClauses <- mapM checkFunClause (declClauses decl)
--     pure decl

-- signatureMatch :: Decl -> Maybe TypeError
-- signatureMatch _decl = Nothing

-- isReversible :: FunctionTypeExpression -> Bool
-- isReversible funType =
--   case funType of
--     TNonReversibleFunctionNoArg _ -> False
--     TNonReversibleFunction _ _ -> False
--     TReversibleFunction _ _ -> True

-- checkReversibleDecl :: Decl -> Either TypeError Decl
-- checkReversibleDecl decl = do
--     -- 
--     -- check that the function doesn't call any non-reversible functions
--     pure decl

-- checkNonReversibleDecl :: Decl -> Either TypeError Decl
-- checkNonReversibleDecl decl = do
--     pure decl

-- checkFunClause :: FunClause -> Either TypeError FunClause
-- checkFunClause clause = do
--  pure clause
