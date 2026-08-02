module TypeCheck.Check (
  checkDecl,
  builtins,
  declOutputType,
  isReversible,
  lookupFunction,
) where

import AST (Decl (..), FunClause (..), Identifier, FunctionTypeExpression (..), TypeExpr (..), PrimType (..), Pattern (..), LeftExpr (..), Expr (..))
import qualified TypedAST as TypedAST
import TypeCheck.Helpers (builtins, requireCompatible, nullaryData, intToNat)
import TypeCheck.Monad (TCState (..), TypeError (..), TC, throwTC)
import Types (Bit (..), Nat (..))
import qualified Data.Map as Map
import Control.Monad.State

-- "given a decl, run in the current TC context, where the declerations are already added to the state, and return the decl"
checkDecl :: Decl -> TC Decl
checkDecl decl = do
  let funTy = declType decl
  _ <- mapM (checkFunClause (declInputType funTy) (declOutputType funTy)) (declClauses decl)
  pure decl


checkFunClause :: Maybe TypeExpr -> TypeExpr -> FunClause -> TC FunClause
checkFunClause inputType outputType clause = do
  resetLiveState
  _ <- bindPattern inputType (clauseParams clause) -- Here the input is stored in the liveVar map
  -- later: check clauseRhs for linearity / types using liveVar
  checkExpr outputType (clauseRhs clause)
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
-- Binds liveVar and returns the elaborated TypedAST pattern.
bindPattern :: Maybe TypeExpr -> Pattern -> TC TypedAST.Pattern
bindPattern Nothing PNoArg =
  pure TypedAST.PNoArg
bindPattern Nothing _ =
  throwTC (FunctionArgumentTypeError "nullary function must use a no-argument pattern")
bindPattern (Just _) PNoArg =
  throwTC (FunctionArgumentTypeError "function with an input type cannot use a no-argument pattern")
bindPattern (Just expectedType) pat =
  bindTypePattern expectedType pat

-- Strip outer Pattern and match against a concrete type.
bindTypePattern :: TypeExpr -> Pattern -> TC TypedAST.Pattern
bindTypePattern expectedType (PLeftExpr le) =
  TypedAST.PLeftExpr <$> bindLeftPattern expectedType le
bindTypePattern _ PNoArg =
  throwTC (FunctionArgumentTypeError "unexpected no-argument pattern")

-- Match a LeftExpr pattern against a concrete type (bind + elab).
bindLeftPattern :: TypeExpr -> LeftExpr -> TC TypedAST.LeftExpr
-- Nullary data (e.g. Peano Z) or variable binding.
bindLeftPattern expectedType (PName name) =
  case Map.lookup name nullaryData of
    Just (dt, ty) -> do
      requireCompatible expectedType ty
      pure (TypedAST.PDataType dt)
    Nothing -> do
      -- Any type can be bound to a single variable (Qubit, Bit, Nat, tuple, ...).
      addLiveVar name expectedType
      pure (TypedAST.PVar name)
-- Tuple: one argument that is a tuple of sub-patterns.
bindLeftPattern (TTuple tys) (PTuple pats)
  | length tys == length pats =
      -- uncurry lets bindLeftPattern (which takes two arguments) be used with each (ty, pat) pair from zip tys pats.
      TypedAST.PTuple <$> mapM (uncurry bindLeftPattern) (zip tys pats)
  | otherwise =
      throwTC (FunctionArgumentTypeError "tuple pattern has wrong arity")
bindLeftPattern (TTuple _) _ =
  throwTC (FunctionArgumentTypeError "expected a tuple pattern")
bindLeftPattern _ (PTuple _) =
  throwTC (FunctionArgumentTypeError "tuple pattern used at non-tuple type")
-- Sized vectors: match list patterns against TVec length (n / n-1).
bindLeftPattern (TVec _ 0) PNil =
  pure TypedAST.PNil
bindLeftPattern (TVec _ _) PNil =
  throwTC (FunctionArgumentTypeError "empty list pattern has wrong length for vector type")
bindLeftPattern (TVec elemTy n) (PCons p ps)
  | n > 0 = do
      p' <- bindLeftPattern elemTy p
      ps' <- bindLeftPattern (TVec elemTy (n - 1)) ps
      pure (TypedAST.PCons p' ps')
  | otherwise =
      throwTC (FunctionArgumentTypeError "cons pattern has wrong length for vector type")
bindLeftPattern (TVec _ _) _ =
  throwTC (FunctionArgumentTypeError "expected a list pattern for vector type")
-- Polymorphic vectors: open length (Qubit[]); tail stays polymorphic.
bindLeftPattern (TPolymorphicVec _) PNil =
  pure TypedAST.PNil
bindLeftPattern (TPolymorphicVec elemTy) (PCons p ps) = do
  p' <- bindLeftPattern elemTy p
  ps' <- bindLeftPattern (TPolymorphicVec elemTy) ps
  pure (TypedAST.PCons p' ps')
bindLeftPattern (TPolymorphicVec _) _ =
  throwTC (FunctionArgumentTypeError "expected a list pattern for polymorphic vector type")
-- List patterns at non-vector types.
bindLeftPattern _ (PCons _ _) =
  throwTC (FunctionArgumentTypeError "list pattern used at non-vector type")
bindLeftPattern _ PNil =
  throwTC (FunctionArgumentTypeError "list pattern used at non-vector type")
bindLeftPattern (TPrim TNat) (PLitUnresolved n)
  | n >= 0 =
      pure (TypedAST.PDataType (TypedAST.LitNat (intToNat n)))   -- no live binding
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
bindLeftPattern (TPrim TBit) (PLitUnresolved n)
  | n == 0 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit False)))
  | n == 1 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit True)))
  | otherwise =
      throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
bindLeftPattern _ (PLitUnresolved _) =
  throwTC (FunctionArgumentTypeError "literal pattern at incompatible type")
-- Peano successor at Nat: fold closed S … Z into LitNat.
bindLeftPattern (TPrim TNat) (PApply "S" arg) = do -- TODO: Make this use a generic function for constructors. 
  arg' <- bindLeftPattern (TPrim TNat) arg
  case arg' of
    TypedAST.PDataType (TypedAST.LitNat nat) ->
      pure (TypedAST.PDataType (TypedAST.LitNat (S nat)))
    _ ->
      throwTC (FunctionArgumentTypeError "Peano successor in patterns must be a closed Nat (fold to LitNat)")
-- Function application is not allowed in patterns.
bindLeftPattern _ (PApply _ _) =
  throwTC (FunctionArgumentTypeError "function application not allowed in patterns")

-- Check an expression against an expected type (Phase 3).
checkExpr :: TypeExpr -> Expr -> TC ()
checkExpr expected (ELeftExpr le) =
  checkLeftExpr expected le
-- Let: synth each RHS, bind pattern at that type, then check body.
checkExpr expected (ELet bindings body) = do
  mapM_ checkLetBinding bindings
  checkExpr expected body
-- Case: synth scrutinee, bind each arm pattern, check body at expected type.
checkExpr expected (ECase scrut arms) = do
  scrutTy <- synthExpr scrut
  forbidQubitMatch scrutTy -- TODO: Vurder om jeg engentlig trenger å forbide matching på qubits da qubits er en opaque datatype
  mapM_ (checkCaseArm scrutTy expected) arms

-- One case arm: bind pattern vars for the body only, then restore liveVar.
checkCaseArm :: TypeExpr -> TypeExpr -> (LeftExpr, Expr) -> TC ()
checkCaseArm scrutTy expected (pat, body) = do
  saved <- gets liveVar
  _ <- bindLeftPattern scrutTy pat
  checkExpr expected body
  modify (\s -> s { liveVar = saved })

-- Reject pattern matching on qubits / qubit vectors (coverage is Phase 5).
forbidQubitMatch :: TypeExpr -> TC ()
forbidQubitMatch (TPrim TQubit) =
  throwTC (FunctionArgumentTypeError "cannot pattern match on Qubit")
forbidQubitMatch (TVec (TPrim TQubit) _) =
  throwTC (FunctionArgumentTypeError "cannot pattern match on Qubit vector")
forbidQubitMatch (TPolymorphicVec (TPrim TQubit)) =
  throwTC (FunctionArgumentTypeError "cannot pattern match on Qubit vector")
forbidQubitMatch _ =
  pure ()

-- Synth RHS type, then bind the let pattern into liveVar.
checkLetBinding :: (LeftExpr, Expr) -> TC ()
checkLetBinding (pat, rhs) = do
  ty <- synthExpr rhs
  _ <- bindLeftPattern ty pat
  pure ()

-- Synthesize the type of an expression.
synthExpr :: Expr -> TC TypeExpr
synthExpr (ELeftExpr le) =
  synthLeftExpr le
synthExpr (ELet bindings body) = do
  mapM_ checkLetBinding bindings
  synthExpr body
-- Case: result type from the first arm; other arms must match it.
synthExpr (ECase scrut arms) = do
  scrutTy <- synthExpr scrut
  forbidQubitMatch scrutTy
  case arms of
    [] ->
      throwTC (FunctionArgumentTypeError "case expression has no arms") --TODO: Should be another error here
    ((pat, body) : rest) -> do
      resultTy <- synthCaseArm scrutTy pat body -- CHecks first arm
      mapM_ (\(p, b) -> checkCaseArm scrutTy resultTy (p, b)) rest -- Checks arms agains type of first arm
      pure resultTy

synthCaseArm :: TypeExpr -> LeftExpr -> Expr -> TC TypeExpr
synthCaseArm scrutTy pat body = do
  saved <- gets liveVar
  _ <- bindLeftPattern scrutTy pat --Typen til condition blir binda med pattern. 
  ty <- synthExpr body
  modify (\s -> s { liveVar = saved })
  pure ty -- Returns the type of the (right hand side) of the case arm

-- Synthesize the type of a left-expression.
synthLeftExpr :: LeftExpr -> TC TypeExpr
synthLeftExpr (PApply "S" arg) = do
  checkLeftExpr (TPrim TNat) arg
  pure (TPrim TNat)
synthLeftExpr (PApply name arg) =
  checkCallResult name (Just arg)
synthLeftExpr (PName name) = do
  lives <- gets liveVar
  case Map.lookup name lives of
    Just ty ->
      pure ty
    Nothing
      | name == "Z" ->
          pure (TPrim TNat)
      | otherwise ->
          checkCallResult name Nothing
-- Lit heuristic without expected type: Nat.
synthLeftExpr (PLitUnresolved n)
  | n >= 0 =
      pure (TPrim TNat)
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
synthLeftExpr (PTuple es) =
  TTuple <$> mapM synthLeftExpr es
synthLeftExpr PNil =
  throwTC (FunctionArgumentTypeError "cannot synthesize type of empty list without expected type")
synthLeftExpr (PCons e es) = do
  elemTy <- synthLeftExpr e
  synthConsTail elemTy 1 es

-- Finish synthesizing a cons list (proper → TVec; improper → TPolymorphicVec).
synthConsTail :: TypeExpr -> Integer -> LeftExpr -> TC TypeExpr
synthConsTail elemTy n PNil =
  pure (TVec elemTy n)
synthConsTail elemTy n (PCons e es) = do
  checkLeftExpr elemTy e
  synthConsTail elemTy (n + 1) es
synthConsTail elemTy _ rest = do
  restTy <- synthLeftExpr rest
  requireCompatible (TPolymorphicVec elemTy) restTy
  pure (TPolymorphicVec elemTy)

-- Check a left-expression against an expected type.
checkLeftExpr :: TypeExpr -> LeftExpr -> TC ()
-- Entry point @Program@: only require the expression is well-typed at its own type.
checkLeftExpr (TPrim TProgram) (PApply name arg) =
  checkCallResult name (Just arg) >> pure ()
checkLeftExpr (TPrim TProgram) (PName name) = do
  lives <- gets liveVar
  case Map.lookup name lives of
    Just _ -> pure ()
    Nothing
      | name == "Z" -> pure ()
      | otherwise -> checkCallResult name Nothing >> pure ()
checkLeftExpr (TPrim TProgram) _ =
  pure ()
-- Peano successor at Nat.
checkLeftExpr (TPrim TNat) (PApply "S" arg) =
  checkLeftExpr (TPrim TNat) arg
-- Function application.
checkLeftExpr expected (PApply name arg) =
  checkCall expected name (Just arg)
-- Live variable must have the expected type.
checkLeftExpr expected (PName name) = do
  lives <- gets liveVar
  case Map.lookup name lives of
    Just ty ->
      requireCompatible expected ty
    Nothing
      -- Peano zero at Nat.
      | name == "Z" ->
          requireCompatible expected (TPrim TNat)
      -- Nullary function call.
      | otherwise ->
          checkCall expected name Nothing
-- Numeric literals at Nat / Bit.
checkLeftExpr (TPrim TNat) (PLitUnresolved n)
  | n >= 0 =
      pure ()
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
checkLeftExpr (TPrim TBit) (PLitUnresolved n)
  | n == 0 || n == 1 =
      pure ()
  | otherwise =
      throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
checkLeftExpr _ (PLitUnresolved _) =
  throwTC (FunctionArgumentTypeError "literal at incompatible type")
-- Tuples.
checkLeftExpr (TTuple tys) (PTuple es)
  | length tys == length es =
      mapM_ (uncurry checkLeftExpr) (zip tys es)
  | otherwise =
      throwTC (FunctionArgumentTypeError "tuple expression has wrong arity")
checkLeftExpr (TTuple _) _ =
  throwTC (FunctionArgumentTypeError "expected a tuple expression")
checkLeftExpr _ (PTuple _) =
  throwTC (FunctionArgumentTypeError "tuple expression used at non-tuple type")
-- Sized vectors.
checkLeftExpr (TVec _ 0) PNil =
  pure ()
checkLeftExpr (TVec _ _) PNil =
  throwTC (FunctionArgumentTypeError "empty list has wrong length for vector type")
checkLeftExpr (TVec elemTy n) (PCons e es)
  | n > 0 = do
      checkLeftExpr elemTy e
      checkLeftExpr (TVec elemTy (n - 1)) es
  | otherwise =
      throwTC (FunctionArgumentTypeError "cons expression has wrong length for vector type")
-- Polymorphic vectors.
checkLeftExpr (TPolymorphicVec _) PNil =
  pure ()
checkLeftExpr (TPolymorphicVec elemTy) (PCons e es) = do
  checkLeftExpr elemTy e
  checkLeftExpr (TPolymorphicVec elemTy) es
-- List at non-vector type / wrong shape for vector expected type.
checkLeftExpr expected (PCons _ _) =
  throwTC (FunctionArgumentTypeError ("list expression used at non-vector type: " ++ show expected))
checkLeftExpr expected PNil =
  throwTC (FunctionArgumentTypeError ("list expression used at non-vector type: " ++ show expected))

-- Check a function call against an expected result type.
checkCall :: TypeExpr -> Identifier -> Maybe LeftExpr -> TC ()
checkCall expected name mArg = do
  out <- checkCallResult name mArg
  requireCompatible expected out

-- Type-check a call and return its result type (no expected-result check).
checkCallResult :: Identifier -> Maybe LeftExpr -> TC TypeExpr
checkCallResult name mArg = do
  mFun <- lookupFunction name
  case mFun of
    Nothing ->
      throwTC (FunctionArgumentTypeError ("unknown function: " ++ name))
    Just funTy ->
      case (funTy, mArg) of
        (TNonReversibleFunctionNoArg out, Nothing) ->
          pure out
        (TNonReversibleFunctionNoArg _, Just _) ->
          throwTC (FunctionArgumentTypeError ("nullary function applied to an argument: " ++ name))
        (TNonReversibleFunction inp out, Just arg) -> do
          checkLeftExpr inp arg
          pure out
        (TReversibleFunction inp out, Just arg) -> do
          checkLeftExpr inp arg
          pure out
        (TNonReversibleFunction _ _, Nothing) ->
          throwTC (FunctionArgumentTypeError ("function missing argument: " ++ name))
        (TReversibleFunction _ _, Nothing) ->
          throwTC (FunctionArgumentTypeError ("function missing argument: " ++ name))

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
