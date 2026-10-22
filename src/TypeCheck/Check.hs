module TypeCheck.Check (
  checkDecl,
) where

import AST (Decl (..), FunClause (..), Identifier, FunctionTypeExpression (..), TypeExpr (..), PrimType (..), Pattern (..), LeftExpr (..), Expr (..))
import qualified TypedAST as TypedAST
import TypeCheck.Helpers (builtins, requireCompatible, nullaryData, succNat, elabFunType, elabType, isConstructorName)
import TypeCheck.CaseChecker (checkPatternCoverage)
import TypeCheck.Error (FunctionArity (..), ReservedNameKind (ConstructorName), TypeError (..))
import TypeCheck.Monad (TCState (..), TC, throwTC)
import Types (Bit (..), intToNat, natToInt)
import qualified Data.Map as Map
import Control.Monad.State

checkDecl :: Decl -> TC TypedAST.Decl
checkDecl decl = do
  let funTy = declType decl
  funTy' <- elabFunType funTy
  clauses <- mapM (checkFunClause (declInputType funTy) (declOutputType funTy)) (declClauses decl)
  modify $ \s -> s { definedClauses = Map.insert (declIdentifier decl) clauses (definedClauses s) }
  pure
    TypedAST.Decl
      { TypedAST.declIdentifier = declIdentifier decl
      , TypedAST.declType = funTy'
      , TypedAST.declClauses = clauses
      }


checkFunClause :: Maybe TypeExpr -> TypeExpr -> FunClause -> TC TypedAST.FunClause
checkFunClause inputType outputType clause = do
  resetVariables
  params <- bindPattern inputType (clauseParams clause) -- binds params into variables
  rhs <- checkExpr outputType (clauseRhs clause)
  pure
    TypedAST.FunClause
      { TypedAST.clauseParams = params
      , TypedAST.clauseRhs = rhs
      }

declInputType :: FunctionTypeExpression -> Maybe TypeExpr
declInputType (TNonReversibleFunctionNoArg _) = Nothing
declInputType (TNonReversibleFunction input _) = Just input
declInputType (TReversibleFunction input _) = Just input

declOutputType :: FunctionTypeExpression -> TypeExpr
declOutputType (TNonReversibleFunctionNoArg output) = output
declOutputType (TNonReversibleFunction _ output) = output
declOutputType (TReversibleFunction _ output) = output

-- Look up a user decl or builtin function signature.
lookupFunction :: Identifier -> TC (Maybe FunctionTypeExpression)
lookupFunction name = do
  decls <- gets declerations
  case Map.lookup name decls of
    Just ty -> pure (Just ty)
    Nothing -> pure (Map.lookup name builtins)

addVariable :: Identifier -> TypeExpr -> TC ()
addVariable name ty = do
  vars <- gets variables
  decls <- gets declerations
  case (Map.lookup name vars, Map.lookup name decls, Map.lookup name builtins, isConstructorName name) of
    (Just _, _, _, _) -> throwTC (DuplicateIdentifierError ("variable already bound: " ++ name))
    (_, Just _, _, _) -> throwTC (DuplicateIdentifierError ("variable name same as function name: " ++ name))
    (_, _, Just _, _) -> throwTC (DuplicateIdentifierError ("variable name same as builtin function name: " ++ name))
    (_, _, _, True) -> throwTC (ReservedNameError name ConstructorName)
    (Nothing, Nothing, Nothing, _) -> modify (\s -> s { variables = Map.insert name ty (variables s) })

-- Resets the typing environment. Used at the start of each function clause.
resetVariables :: TC ()
resetVariables =
  modify (\s -> s { variables = mempty })


-- Match clause pattern against the function's input type (Nothing = nullary).
-- Binds variables and returns the elaborated TypedAST pattern.
bindPattern :: Maybe TypeExpr -> Pattern -> TC TypedAST.Pattern
bindPattern Nothing PNoArg =
  pure TypedAST.PNoArg
bindPattern Nothing _ =
  throwTC (InvalidPatternError "nullary function must use a no-argument pattern")
bindPattern (Just _) PNoArg =
  throwTC (InvalidPatternError "function with an input type cannot use a no-argument pattern")
bindPattern (Just expectedType) pat =
  bindTypePattern expectedType pat

bindTypePattern :: TypeExpr -> Pattern -> TC TypedAST.Pattern
bindTypePattern expectedType (PLeftExpr le) =
  TypedAST.PLeftExpr <$> bindLeftPattern expectedType le
bindTypePattern _ PNoArg =
  throwTC (InvalidPatternError "unexpected no-argument pattern")

-- Match a LeftExpr pattern against a concrete type (bind + elab).
bindLeftPattern :: TypeExpr -> LeftExpr -> TC TypedAST.LeftExpr
-- Nullary data (e.g. Peano Zero) or variable binding.
bindLeftPattern expectedType (PName name) =
  case Map.lookup name nullaryData of
    Just (dt, ty) -> do
      requireCompatible expectedType ty
      pure (TypedAST.PDataType dt)
    Nothing -> do
      -- Any type can be bound to a single variable (Qubit, Bit, Nat, tuple, ...).
      addVariable name expectedType
      pure (TypedAST.PVar name)
-- Tuple: one argument that is a tuple of sub-patterns.
bindLeftPattern (TTuple tys) (PTuple pats)
  | length tys == length pats =
      TypedAST.PTuple <$> mapM (uncurry bindLeftPattern) (zip tys pats)
  | otherwise =
      throwTC (InvalidPatternError "tuple pattern has wrong arity")
bindLeftPattern (TTuple _) _ =
  throwTC (InvalidPatternError "expected a tuple pattern")
bindLeftPattern _ (PTuple _) =
  throwTC (InvalidPatternError "tuple pattern used at non-tuple type")
-- Sized vectors: match list patterns against TVec length (n / n-1).
bindLeftPattern (TVec _ 0) PNil =
  pure TypedAST.PNil
bindLeftPattern (TVec _ _) PNil =
  throwTC (InvalidPatternError "empty list pattern has wrong length for vector type")
bindLeftPattern (TVec elemTy n) (PCons p ps)
  | n > 0 = do
      p' <- bindLeftPattern elemTy p
      ps' <- bindLeftPattern (TVec elemTy (n - 1)) ps
      pure (TypedAST.PCons p' ps')
  | otherwise =
      throwTC (InvalidPatternError "cons pattern has wrong length for vector type")
bindLeftPattern (TVec _ _) _ =
  throwTC (InvalidPatternError "expected a list pattern for vector type")
-- List patterns at non-vector types.
bindLeftPattern _ (PCons _ _) =
  throwTC (InvalidPatternError "list pattern used at non-vector type")
bindLeftPattern _ PNil =
  throwTC (InvalidPatternError "list pattern used at non-vector type")
bindLeftPattern (TPrim TNat) (PLitUnresolved n)
  | n >= 0 =
      pure (TypedAST.PDataType (TypedAST.LitNat (intToNat n)))   -- no live binding
  | otherwise =
      throwTC (InvalidPatternError "Nat literal must be non-negative")
bindLeftPattern (TPrim TBit) (PLitUnresolved n)
  | n == 0 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit False)))
  | n == 1 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit True)))
  | otherwise =
      throwTC (InvalidPatternError "Bit literal must be 0 or 1")
bindLeftPattern _ (PLitUnresolved _) =
  throwTC (InvalidPatternError "literal pattern at incompatible type")
-- Peano successor at Nat: fold closed Succ … Zero into LitNat.
bindLeftPattern (TPrim TNat) (PApply "Succ" arg) =
  bindLeftPattern (TPrim TNat) arg >>= succNat
-- Function application is not allowed in patterns.
bindLeftPattern _ (PApply _ _) =
  throwTC (InvalidPatternError "function application not allowed in patterns")

-- Check an expression against an expected type (also build TypedAST).
checkExpr :: TypeExpr -> Expr -> TC TypedAST.Expr
checkExpr expected (ELeftExpr le) =
  TypedAST.ELeftExpr <$> checkLeftExpr expected le
-- Let: synth each RHS, bind pattern at that type, then check body.
checkExpr expected (ELet bindings body) = do
  bindings' <- mapM checkLetBinding bindings
  body' <- checkExpr expected body
  pure (TypedAST.ELetExpr bindings' body')
-- Case: synth scrutinee, bind each arm pattern, check body at expected type.
-- Qubit opacity via pattern rules (no forbidQubitMatch); register split on vectors still ok.
checkExpr _ (ECase _ []) =
  throwTC EmptyCaseError
checkExpr expected (ECase scrut arms) = do
  (scrutTy, scrut') <- synthExpr scrut
  arms' <- mapM (checkCaseArm scrutTy expected) arms
  ty' <- elabType scrutTy
  checkPatternCoverage (Just ty') (map (TypedAST.PLeftExpr . fst) arms') (map snd arms')
  pure (TypedAST.ECase scrut' arms')

-- One case arm: bind pattern vars for the body only, then restore variables.
checkCaseArm :: TypeExpr -> TypeExpr -> (LeftExpr, Expr) -> TC (TypedAST.LeftExpr, TypedAST.Expr)
checkCaseArm scrutTy expected (pat, body) = do
  saved <- gets variables
  pat' <- bindLeftPattern scrutTy pat
  body' <- checkExpr expected body
  modify (\s -> s { variables = saved })
  pure (pat', body')

-- Synth RHS type, bind the let pattern into variables, return TypedAST binding.
checkLetBinding :: (LeftExpr, Expr) -> TC (TypedAST.Pattern, TypedAST.Expr)
checkLetBinding (pat, rhs) = do
  (ty, rhs') <- synthExpr rhs
  pat' <- bindLeftPattern ty pat
  pure (TypedAST.PLeftExpr pat', rhs')

-- TODO: Rename to inferType or something similar.
-- Synthesize the type of an expression (also build TypedAST).
synthExpr :: Expr -> TC (TypeExpr, TypedAST.Expr)
synthExpr (ELeftExpr le) = do
  (ty, le') <- synthLeftExpr le
  pure (ty, TypedAST.ELeftExpr le')
synthExpr (ELet bindings body) = do
  bindings' <- mapM checkLetBinding bindings
  (ty, body') <- synthExpr body
  pure (ty, TypedAST.ELetExpr bindings' body')
-- Case: result type from the first arm; other arms must match it.
synthExpr (ECase scrut arms) = do
  (scrutTy, scrut') <- synthExpr scrut
  case arms of
    [] ->
      throwTC EmptyCaseError
    ((pat, body) : rest) -> do
      (resultTy, firstArm) <- synthCaseArm scrutTy pat body -- Checks first arm
      restArms <- mapM (checkCaseArm scrutTy resultTy) rest -- Checks arms agains type of first arm
      let arms' = firstArm : restArms
      ty' <- elabType scrutTy
      checkPatternCoverage (Just ty') (map (TypedAST.PLeftExpr . fst) arms') (map snd arms')
      pure (resultTy, TypedAST.ECase scrut' arms')

synthCaseArm :: TypeExpr -> LeftExpr -> Expr -> TC (TypeExpr, (TypedAST.LeftExpr, TypedAST.Expr))
synthCaseArm scrutTy pat body = do
  saved <- gets variables
  pat' <- bindLeftPattern scrutTy pat --Typen til condition blir binda med pattern. 
  (ty, body') <- synthExpr body
  modify (\s -> s { variables = saved })
  pure (ty, (pat', body')) -- Returns the type of the (right hand side) of the case arm

-- Resolve a bare name as a bound variable, nullary data, or nullary function.
resolveName :: Identifier -> TC (TypeExpr, TypedAST.LeftExpr)
resolveName name = do
  vars <- gets variables
  case (Map.lookup name vars, Map.lookup name nullaryData) of
    (Just ty, _) ->
      pure (ty, TypedAST.PVar name)
    (Nothing, Just (dt, ty)) ->
      pure (ty, TypedAST.PDataType dt)
    (Nothing, Nothing) ->
      checkCallResult name Nothing

-- Synthesize the type of a left-expression (also build TypedAST).
synthLeftExpr :: LeftExpr -> TC (TypeExpr, TypedAST.LeftExpr)
synthLeftExpr (PApply "Succ" arg) = do
  arg' <- checkLeftExpr (TPrim TNat) arg
  result <- succNat arg'
  pure (TPrim TNat, result)
synthLeftExpr (PApply name arg) =
  checkCallResult name (Just arg)
synthLeftExpr (PName name) =
  resolveName name
-- Lit heuristic without expected type: Nat.
synthLeftExpr (PLitUnresolved n)
  | n >= 0 =
      pure (TPrim TNat, TypedAST.PDataType (TypedAST.LitNat (intToNat n)))
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
synthLeftExpr (PTuple es) = do
  pairs <- mapM synthLeftExpr es
  pure (TTuple (map fst pairs), TypedAST.PTuple (map snd pairs))
synthLeftExpr PNil =
  throwTC (CannotSynthesizeError "empty list without expected type")
synthLeftExpr (PCons e es) = do
  (elemTy, e') <- synthLeftExpr e
  (ty, es') <- synthConsTail elemTy 1 es
  pure (ty, TypedAST.PCons e' es')

synthConsTail :: TypeExpr -> Integer -> LeftExpr -> TC (TypeExpr, TypedAST.LeftExpr)
synthConsTail elemTy n PNil =
  pure (TVec elemTy n, TypedAST.PNil)
synthConsTail elemTy n (PCons e es) = do
  e' <- checkLeftExpr elemTy e
  (ty, es') <- synthConsTail elemTy (n + 1) es
  pure (ty, TypedAST.PCons e' es')
-- The tail is a vector, and each cons in front adds one to its length.
synthConsTail elemTy n rest = do
  (restTy, rest') <- synthLeftExpr rest
  case restTy of
    TVec e k | e == elemTy ->
      pure (TVec elemTy (n + k), rest')
    _ ->
      throwTC (CannotSynthesizeError "list tail must be a vector of the same element type")


-- Check a left-expression against an expected type (also build TypedAST).
checkLeftExpr :: TypeExpr -> LeftExpr -> TC TypedAST.LeftExpr
-- Peano successor at Nat: fold closed Succ … Zero into LitNat.
checkLeftExpr (TPrim TNat) (PApply "Succ" arg) =
  checkLeftExpr (TPrim TNat) arg >>= succNat
-- Function application.
checkLeftExpr expected (PApply name arg) =
  checkCall expected name (Just arg)
-- Live variable, nullary data, or nullary function.
checkLeftExpr expected (PName name) = do
  (actual, name') <- resolveName name
  requireCompatible expected actual
  pure name'
-- Numeric literals at Nat / Bit.
checkLeftExpr (TPrim TNat) (PLitUnresolved n)
  | n >= 0 =
      pure (TypedAST.PDataType (TypedAST.LitNat (intToNat n)))
  | otherwise =
      throwTC (FunctionArgumentTypeError "Nat literal must be non-negative")
checkLeftExpr (TPrim TBit) (PLitUnresolved n)
  | n == 0 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit False)))
  | n == 1 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit True)))
  | otherwise =
      throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
checkLeftExpr _ (PLitUnresolved _) =
  throwTC (FunctionArgumentTypeError "literal at incompatible type")
-- Tuples.
checkLeftExpr (TTuple tys) (PTuple es)
  | length tys == length es =
      TypedAST.PTuple <$> mapM (uncurry checkLeftExpr) (zip tys es)
  | otherwise =
      throwTC (FunctionArgumentTypeError "tuple expression has wrong arity")
checkLeftExpr (TTuple _) _ =
  throwTC (FunctionArgumentTypeError "expected a tuple expression")
checkLeftExpr _ (PTuple _) =
  throwTC (FunctionArgumentTypeError "tuple expression used at non-tuple type")
-- Sized vectors.
checkLeftExpr (TVec _ 0) PNil =
  pure TypedAST.PNil
checkLeftExpr (TVec _ _) PNil =
  throwTC (FunctionArgumentTypeError "empty list has wrong length for vector type")
checkLeftExpr (TVec elemTy n) (PCons e es)
  | n > 0 = do
      e' <- checkLeftExpr elemTy e
      es' <- checkLeftExpr (TVec elemTy (n - 1)) es
      pure (TypedAST.PCons e' es')
  | otherwise =
      throwTC (FunctionArgumentTypeError "cons expression has wrong length for vector type")
-- List at non-vector type / wrong shape for vector expected type.
checkLeftExpr expected (PCons _ _) =
  throwTC (FunctionArgumentTypeError ("list expression used at non-vector type: " ++ show expected))
checkLeftExpr expected PNil =
  throwTC (FunctionArgumentTypeError ("list expression used at non-vector type: " ++ show expected))

-- Check a function call against an expected result type; return TypedAST app node.
checkCall :: TypeExpr -> Identifier -> Maybe LeftExpr -> TC TypedAST.LeftExpr
checkCall expected name mArg = do
  (out, le') <- checkCallResult name mArg
  requireCompatible expected out
  pure le'

-- Type-check a call
checkCallResult :: Identifier -> Maybe LeftExpr -> TC (TypeExpr, TypedAST.LeftExpr)
checkCallResult "qinit" (Just arg) = do
  arg' <- checkLeftExpr (TPrim TNat) arg
  n <- expectClosedNat arg'
  pure (TVec (TPrim TQubit) n, TypedAST.PAppFunction "qinit" arg')
checkCallResult "measure" (Just arg) = do
  (argTy, arg') <- synthLeftExpr arg
  case argTy of
    TVec (TPrim TQubit) n ->
      pure (TVec (TPrim TBit) n, TypedAST.PAppFunction "measure" arg')
    _ ->
      throwTC (FunctionArgumentTypeError "measure expects a qubit vector")
checkCallResult name mArg = do
  mFun <- lookupFunction name
  case mFun of
    Nothing ->
      throwTC (UnknownFunctionError name)
    Just funTy ->
      case (funTy, mArg) of
        (TNonReversibleFunctionNoArg out, Nothing) ->
          pure (out, TypedAST.PAppFunctionNoArg name)
        (TNonReversibleFunctionNoArg _, Just _) ->
          throwTC (FunctionArityError name NoArguments OneArgument)
        (TNonReversibleFunction inp out, Just arg) -> do
          arg' <- checkLeftExpr inp arg
          pure (out, TypedAST.PAppFunction name arg')
        (TReversibleFunction inp out, Just arg) -> do
          arg' <- checkLeftExpr inp arg
          pure (out, TypedAST.PAppFunction name arg')
        (TNonReversibleFunction _ _, Nothing) ->
          throwTC (FunctionArityError name OneArgument NoArguments)
        (TReversibleFunction _ _, Nothing) ->
          throwTC (FunctionArityError name OneArgument NoArguments)

expectClosedNat :: TypedAST.LeftExpr -> TC Integer
expectClosedNat (TypedAST.PDataType (TypedAST.LitNat nat)) =
  pure (fromIntegral (natToInt nat))
expectClosedNat _ =
  throwTC (FunctionArgumentTypeError "qinit size must be a closed Nat number")

