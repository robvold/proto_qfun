module TypeCheck.Checker (
  checkDecl,
) where

import AST 
import qualified TypedAST as TypedAST
import TypeCheck.Helpers (builtins, isBuiltinName, requireCompatible, elabFunType, elabType, nestLets)
import TypeCheck.CaseChecker (checkPatternCoverage)
import TypeCheck.Error (FunctionArity (..), TypeError (..))
import TypeCheck.Monad (TCState (..), TC, throwTC)
import Types (Bit (..))
import qualified Data.Map as Map
import Control.Monad.State
import Control.Monad (unless, when)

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

reversibleArrow :: Identifier -> TC (TypeExpr, TypeExpr)
reversibleArrow name = do
  mFun <- lookupFunction name
  case mFun of
    Just (TReversibleFunction inp out) -> pure (inp, out)
    Just _ -> throwTC (FunctionArgumentTypeError (name ++ " must be <->"))
    Nothing -> throwTC (UnknownFunctionError name)

-- Look up a user decl or builtin function signature.
lookupFunction :: Identifier -> TC (Maybe FunctionTypeExpression)
lookupFunction name = do
  decls <- gets declerations
  case Map.lookup name decls of
    Just ty -> pure (Just ty)
    Nothing -> pure (fmap fst (Map.lookup name builtins))

addVariable :: Identifier -> TypeExpr -> TC ()
addVariable name ty = do
  vars <- gets variables
  decls <- gets declerations
  case (Map.lookup name vars, Map.lookup name decls, isBuiltinName name) of
    (Just _, _, _) -> throwTC (DuplicateIdentifierError ("variable already bound: " ++ name))
    (_, Just _, _) -> throwTC (DuplicateIdentifierError ("variable name same as function name: " ++ name))
    (_, _, True) -> throwTC (DuplicateIdentifierError ("variable name same as builtin function name: " ++ name))
    (Nothing, Nothing, False) -> modify (\s -> s { variables = Map.insert name ty (variables s) })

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

-- Match a LeftExpr pattern against a type
bindLeftPattern :: TypeExpr -> LeftExpr -> TC TypedAST.LeftExpr
bindLeftPattern expectedType (PName name) = 
  addVariable name expectedType >>
  pure (TypedAST.PVar name)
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
bindLeftPattern (TPrim TBit) (PBitLit n)
  | n == 0 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit False)))
  | n == 1 =
      pure (TypedAST.PDataType (TypedAST.LitBit (Bit True)))
  | otherwise =
      throwTC (InvalidPatternError "Bit literal must be 0 or 1")
bindLeftPattern _ (PBitLit _) =
  throwTC (InvalidPatternError "literal pattern at incompatible type")
bindLeftPattern _ (PQinit _) =
  throwTC (InvalidPatternError "qinit is not allowed in a pattern")
-- Function application is not allowed in patterns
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
  pure (nestLets bindings' body')
-- Case: synth scrutinee, bind each arm pattern, check body at expected type.
-- Qubit opacity via pattern rules (no forbidQubitMatch); register split on vectors still ok.
checkExpr _ (ECase _ []) =
  throwTC EmptyCaseError
checkExpr expected (ECase scrut arms) = do
  (scrutTy, scrut') <- synthExpr scrut
  arms' <- mapM (checkCaseArm scrutTy expected) arms
  ty' <- elabType scrutTy
  checkPatternCoverage (Just ty') (map (TypedAST.PLeftExpr . fst) arms')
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

-- Infer the type of an expression.
synthExpr :: Expr -> TC (TypeExpr, TypedAST.Expr)
synthExpr (ELeftExpr le) = do
  (ty, le') <- synthLeftExpr le
  pure (ty, TypedAST.ELeftExpr le')
synthExpr (ELet bindings body) = do
  bindings' <- mapM checkLetBinding bindings
  (ty, body') <- synthExpr body
  pure (ty, nestLets bindings' body')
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
      checkPatternCoverage (Just ty') (map (TypedAST.PLeftExpr . fst) arms')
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
  case Map.lookup name vars of
    (Just ty) ->
      pure (ty, TypedAST.PVar name)
    (Nothing) ->
      checkCallResult name Nothing

-- Synthesize the type of a left-expression (also build TypedAST).
synthLeftExpr :: LeftExpr -> TC (TypeExpr, TypedAST.LeftExpr)
synthLeftExpr (PQinit n) =
  pure (TVec (TPrim TQubit) n, TypedAST.PQinit n)
synthLeftExpr (PApply callee arg) =
  checkApply callee arg
synthLeftExpr (PBitLit 0) =
  pure (TPrim TBit, TypedAST.PDataType (TypedAST.LitBit (Bit False)))
synthLeftExpr (PBitLit 1) =
  pure (TPrim TBit, TypedAST.PDataType (TypedAST.LitBit (Bit True)))
synthLeftExpr (PBitLit _) =
  throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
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
synthConsTail elemTy n rest = do
  (restTy, rest') <- synthLeftExpr rest
  case restTy of
    TVec e k | e == elemTy ->
      pure (TVec elemTy (n + k), rest')
    _ ->
      throwTC (CannotSynthesizeError "list tail must be a vector of the same element type")


-- Check a left-expression against an expected type.
checkLeftExpr :: TypeExpr -> LeftExpr -> TC TypedAST.LeftExpr
checkLeftExpr expected (PQinit n) = do
  requireCompatible expected (TVec (TPrim TQubit) n)
  pure $ TypedAST.PQinit n
checkLeftExpr (TPrim TBit) (PBitLit 0) =
  pure (TypedAST.PDataType (TypedAST.LitBit (Bit False)))
checkLeftExpr (TPrim TBit) (PBitLit 1) =
  pure (TypedAST.PDataType (TypedAST.LitBit (Bit True)))
checkLeftExpr (TPrim TBit) (PBitLit _) =
  throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
checkLeftExpr _ (PBitLit _) =
  throwTC (FunctionArgumentTypeError "literal at incompatible type")
checkLeftExpr expected (PApply callee arg) = do
  (ty, node) <- checkApply callee arg
  requireCompatible expected ty
  pure node
checkLeftExpr expected (PName name) = do
  (actual, name') <- resolveName name
  requireCompatible expected actual
  pure name'
checkLeftExpr (TTuple tys) (PTuple es)
  | length tys == length es =
      TypedAST.PTuple <$> mapM (uncurry checkLeftExpr) (zip tys es)
  | otherwise =
      throwTC (FunctionArgumentTypeError "tuple expression has wrong arity")
checkLeftExpr (TTuple _) _ =
  throwTC (FunctionArgumentTypeError "expected a tuple expression")
checkLeftExpr _ (PTuple _) =
  throwTC (FunctionArgumentTypeError "tuple expression used at non-tuple type")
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

checkApply :: Callee -> LeftExpr -> TC (TypeExpr, TypedAST.LeftExpr)
checkApply (CName name) arg =
  checkCallResult name (Just arg)
checkApply (CCtrl c) arg = do
  (inp, out, func) <- plainArrow c
  case arg of
    PTuple [controlqubits, targetqubits] -> do
      (qt, q') <- synthLeftExpr controlqubits
      x' <- checkLeftExpr inp targetqubits
      pure (TTuple [qt, out], TypedAST.PCtrl (func (TypedAST.PTuple [q', x'])))
    _ ->
      throwTC (FunctionArgumentTypeError "ctrl expects a pair (q, x)")
checkApply callee arg = do
  (inpType, out, func) <- plainArrow callee
  arg' <- checkLeftExpr inpType arg
  pure (out, func arg')

-- Given the callee, returns the input type, output type and a function
plainArrow :: Callee -> TC (TypeExpr, TypeExpr, TypedAST.LeftExpr -> TypedAST.LeftExpr)
plainArrow (CName name) = do
  (inp, out) <- reversibleArrow name
  pure (inp, out, appNode name)
plainArrow (CUncall c) = do
  (inp, out, mk) <- plainArrow c
  pure (out, inp, \arg -> TypedAST.PUncall (mk TypedAST.PNil) arg)
plainArrow (CCtrl _) = -- TODO: think about this
  throwTC (FunctionArgumentTypeError "ctrl must be the outer prefix")
plainArrow (CLift c) = do
  (inp, out, mk) <- plainArrow c
  unless (hasBit inp || hasBit out) $
    throwTC (FunctionArgumentTypeError "lift expects a bit type")
  pure (bitsToQubits inp, bitsToQubits out, \arg -> TypedAST.PLift (mk TypedAST.PNil) arg)  
  where 
    bitsToQubits :: TypeExpr -> TypeExpr
    bitsToQubits (TPrim TBit) = TPrim TQubit
    bitsToQubits (TPrim t) = TPrim t
    bitsToQubits (TVec t n) = TVec (bitsToQubits t) n
    bitsToQubits (TTuple ts) = TTuple (map bitsToQubits ts)
    hasBit :: TypeExpr -> Bool
    hasBit (TPrim TBit) = True
    hasBit (TPrim _) = False
    hasBit (TVec t _) = hasBit t
    hasBit (TTuple ts) = any hasBit ts



-- Type-check a call
checkCallResult :: Identifier -> Maybe LeftExpr -> TC (TypeExpr, TypedAST.LeftExpr)
checkCallResult "measure" (Just arg) = do
  (argTy, arg') <- synthLeftExpr arg
  case argTy of
    TVec (TPrim TQubit) n ->
      pure (TVec (TPrim TBit) n, TypedAST.PBuiltin TypedAST.BMeasure arg')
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
        (TNonReversibleFunction inp out, Just arg) -> do
          arg' <- checkLeftExpr inp arg
          pure (out, appNode name arg')
        (TReversibleFunction inp out, Just arg) -> do
          arg' <- checkLeftExpr inp arg
          pure (out, appNode name arg')
        (TNonReversibleFunctionNoArg _, Just _) ->
          throwTC (FunctionArityError name NoArguments OneArgument)
        (_, _) ->
          throwTC (FunctionArityError name OneArgument NoArguments)

appNode :: Identifier -> TypedAST.LeftExpr -> TypedAST.LeftExpr
appNode fun argNode = case Map.lookup fun builtins of
  Just (_, tag) -> TypedAST.PBuiltin tag argNode
  _ -> TypedAST.PAppFunction fun argNode
