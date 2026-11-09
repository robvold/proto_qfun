-- | Straight-line lowering of typed expressions to HQP steps.
module Compile.Lower (
  compileExpr,
) where

import Control.Monad (unless, when, zipWithM)
import Control.Monad.State (get, gets, modify, put)
import qualified Data.Map as Map
import Compile.Error (CompileError (..))
import Compile.Helpers (at1, composeFull, cxAt, dsBits, ccxAt)
import Compile.Monad
  ( Comp,
    CompState (..),
    DeclMap,
    Value (..),
    bindName,
    emitGate,
    emitStep,
    expectNat,
    expectWires,
    expectBits,
    flushPending,
    widthOfRegister,
    throwC,
    unsupported,
    valueKind,
  )
import HQP.QOp.Syntax (QOp (..), Step (..))
import qualified TypedAST as T
import Types (Bit (..), natToInt)

------------------------------------------------------------------------
-- Expressions
------------------------------------------------------------------------

compileExpr :: DeclMap -> T.Expr -> Comp Value
compileExpr decls expr = case expr of
  T.ELetExpr binds body -> do
    mapM_ (compileBind decls) binds
    compileExpr decls body
  T.ECase scrut arms -> compileCase decls scrut arms
  T.ELeftExpr le -> compileLeft decls le

compileBind :: DeclMap -> (T.Pattern, T.Expr) -> Comp ()
compileBind decls (pat, rhs) = do
  val <- compileExpr decls rhs
  bindPattern pat val

compileLeft :: DeclMap -> T.LeftExpr -> Comp Value
compileLeft decls lExpr = case lExpr of
  T.PVar name ->
    gets (Map.lookup name . csEnv) >>= \case
      Just v' -> pure v'
      Nothing -> throwC (UnboundVariableError name)
  T.PDataType (T.LitNat n) -> pure $ VNat (natToInt n)
  T.PDataType (T.LitBit _) ->
    throwC (UnsupportedError "bare bit literals outside bit-case")
  T.PNil -> pure $ VWires []
  T.PCons a b -> do
    va <- compileLeft decls a
    vb <- compileLeft decls b
    case (va, vb) of
      (VWires xs, VWires ys) -> pure $ VWires (xs ++ ys)
      (VBits xs, VBits ys) -> pure $ VBits (xs ++ ys)
      (VWires xs, VBits []) -> pure $ VWires xs
      (VBits xs, VWires []) -> pure $ VBits xs
      _ ->
        throwC (ValueKindMismatchError "cons" (valueKind va) (valueKind vb))
  T.PTuple xs -> VTuple <$> traverse (compileLeft decls) xs
  T.PBuiltin b arg -> compileBuiltin decls b arg
  T.PAppFunctionNoArg name -> compileAppNoArg decls name
  T.PAppFunction name arg -> compileApp decls name arg

compileAppNoArg :: DeclMap -> T.Identifier -> Comp Value
compileAppNoArg decls name =
  case Map.lookup name decls of
    Just d -> callUserNoArg decls d
    Nothing -> throwC (UnknownFunctionError name)

compileBuiltin :: DeclMap -> T.Builtin -> T.LeftExpr -> Comp Value
compileBuiltin decls b arg = case b of
  T.BQinit -> do
    width <- expectNat "qinit" =<< compileLeft decls arg
    have <- gets csWidth
    case have of
      Just _ -> unsupported "multiple qinit (single register only for now)"
      Nothing -> do
        modify $ \s -> s {csWidth = Just width}
        pure $ VWires [0 .. width - 1]
  T.BH -> gate1q H
  T.BX -> gate1q X
  T.BY -> gate1q Y
  T.BZ -> gate1q Z
  T.BS -> gate1q (R Z (1 / 2))
  T.BT -> gate1q (R Z (1 / 4))
  T.BI -> do
    ws <- expectWires name =<< compileLeft decls arg
    case ws of
      [_] -> pure $ VWires ws
      _ -> throwC (InvalidOpError ("I expects 1 qubit(s), got " ++ show (length ws)))
  T.BCNOT -> cnot
  T.BToffoli -> ccx
  T.BMeas -> do
    ws <- expectWires name =<< compileLeft decls arg
    case ws of
      [w] -> measureWires [w]
      _ -> throwC (InvalidOpError ("meas expects 1 qubit(s), got " ++ show (length ws)))
  T.BMeasure -> do
    ws <- expectWires name =<< compileLeft decls arg
    when (null ws) $ throwC (InvalidOpError "measure of empty register")
    measureWires ws
  where
    name = show b
    gate1q g = do
      ws <- expectWires name =<< compileLeft decls arg
      case ws of
        [w] -> do
          n <- widthOfRegister
          emitGate (at1 n w g)
          pure $ VWires [w]
        _ -> throwC (InvalidOpError (name ++ " expects 1 qubit(s), got " ++ show (length ws)))
    cnot = do
      ws <- expectWires name =<< compileLeft decls arg
      case ws of
        [c, t] -> do
          when (c == t) $ throwC (InvalidOpError $ name ++ " control and target are the same wire")
          n <- widthOfRegister
          emitGate (cxAt n c t)
          pure $ VWires [c, t]
        _ -> throwC (InvalidOpError (name ++ " expects 2 qubit(s), got " ++ show (length ws)))
    ccx = do
      ws <- expectWires name =<< compileLeft decls arg
      case ws of
        [c0, c1, t] -> do
          when (c0 == t || c1 == t || c0 == c1) $
            throwC (InvalidOpError $ name ++ " control and target are the same wire")
          n <- widthOfRegister
          emitGate (ccxAt n c0 c1 t)
          pure $ VWires [c0, c1, t]
        _ -> throwC (InvalidOpError (name ++ " expects 3 qubit(s), got " ++ show (length ws)))

compileApp :: DeclMap -> T.Identifier -> T.LeftExpr -> Comp Value
compileApp decls name arg =
  case Map.lookup name decls of
    Just d -> callUser decls d arg
    Nothing -> throwC (UnknownFunctionError name)


withFreshEnv :: Comp a -> Comp a
withFreshEnv m = do
  env0 <- gets csEnv
  modify $ \s -> s {csEnv = Map.empty}
  result <- m
  modify $ \s -> s {csEnv = env0}
  pure result

callUserNoArg :: DeclMap -> T.Decl -> Comp Value
callUserNoArg decls decl = case T.declClauses decl of
  [T.FunClause {T.clauseParams = T.PNoArg, T.clauseRhs = rhs}] ->
    withFreshEnv $ compileExpr decls rhs
  [T.FunClause {T.clauseParams = T.PLeftExpr _}] ->
    throwC (FunctionArityError (T.declIdentifier decl) "expected 1 argument, got none")
  _ ->
    unsupported ("multi-clause or empty function: " ++ T.declIdentifier decl)

callUser :: DeclMap -> T.Decl -> T.LeftExpr -> Comp Value
callUser decls decl arg = case T.declClauses decl of
  [T.FunClause {T.clauseParams = T.PLeftExpr pat, T.clauseRhs = rhs}] -> do
    argVal <- compileLeft decls arg
    withFreshEnv $ do
      bindLeft pat argVal
      compileExpr decls rhs
  [T.FunClause {T.clauseParams = T.PNoArg}] ->
    throwC (FunctionArityError (T.declIdentifier decl) "expected no arguments, got 1")
  _ ->
    unsupported ("multi-clause or empty function: " ++ T.declIdentifier decl)

measureWires :: [Int] -> Comp Value
measureWires ws = do
  flushPending
  emitStep (Measure ws)
  pure $ VBits ws

------------------------------------------------------------------------
-- Case compilation
------------------------------------------------------------------------

compileCase :: DeclMap -> T.Expr -> [(T.LeftExpr, T.Expr)] -> Comp Value
compileCase decls scrut arms = do
  scrutValue <- compileExpr decls scrut
  scrutWires <- expectBits "case scrutinee" scrutValue
  (wires', arms') <- expand decls scrutWires arms
  case flips wires' arms' of
    Just xs -> emitXs xs >> pure (VBits wires')
    Nothing -> select decls wires' arms'

-- | Joins nested cases into one case
expand :: DeclMap -> [Int] -> [(T.LeftExpr, T.Expr)] -> Comp ([Int], [(T.LeftExpr, T.Expr)])
expand decls wires arms = case arms of
  (_, T.ECase s _) : _
    | all (\case (_, T.ECase s' _) -> s' == s; _ -> False) arms -> do
        inner <- expectBits "case scrutinee" =<< compileExpr decls s
        expand decls (wires ++ inner) [(T.PCons p q, e) | (p, T.ECase _ as) <- arms, (q, e) <- as]
  _ -> pure (wires, arms)

-- | Wires to X, when every arm is only literals and copied names. One arm is enough: overlap already rejected the rest.
flips :: [Int] -> [(T.LeftExpr, T.Expr)] -> Maybe [Int]
flips wires arms = do
  rows <- traverse arm arms
  firstRow : _ <- pure rows
  pure [w | (w, True) <- zip wires firstRow]
  where
    n = length wires
    arm (pat, T.ELeftExpr rhs) = do
      ps <- slots n pat
      rs <- slots n rhs
      zipWithM neq ps rs
    arm _ = Nothing
    neq (Just p) (Just r) = Just (p /= r)
    neq Nothing Nothing = Just False
    neq _ _ = Nothing

-- | One slot per wire. Nothing is a copied name, Just is a literal bit.
slots :: Int -> T.LeftExpr -> Maybe [Maybe Bool]
slots n (T.PDataType (T.LitBit (Bit b))) | n == 1 = Just [Just b]
slots n (T.PVar _) | n >= 1 = Just (replicate n Nothing)
slots n (T.PCons a b) | n >= 1 = (++) <$> slots 1 a <*> slots (n - 1) b
slots 0 T.PNil = Just []
slots _ _ = Nothing

emitXs :: [Int] -> Comp ()
emitXs [] = pure ()
emitXs ws = do
  reg <- widthOfRegister
  mapM_ (\w -> emitGate (at1 reg w X)) ws

-- | DirectSum of the arm circuits. The scrutinee wires are the controls.
select :: DeclMap -> [Int] -> [(T.LeftExpr, T.Expr)] -> Comp Value
select decls wires arms = do
  leaves <- traverse arm arms
  n <- widthOfRegister
  op <- either throwC pure $ dsBits n wires [(p, u) | (p, u, _, _) <- leaves]
  emitGate op
  case leaves of
    (_, _, Nothing, v) : _ -> pure (VTuple [VBits wires, v])
    (_, _, Just mws, _) : _ -> measureWires mws >> pure (VBits (wires ++ mws))
    [] -> throwC (CompileBugError "empty case")
  where
    arm (pat, body) = do
      path <- maybe (unsupported "variable bit in case arm is not compiled yet") pure (bitPath pat)
      (u, m, v) <- ghost decls =<< quantumArmExpr path body
      pure (path, u, m, v)

-- Bit literals from a left expression.
bitPath :: T.LeftExpr -> Maybe [Bool]
bitPath (T.PDataType (T.LitBit (Bit b))) = Just [b]
bitPath T.PNil = Just []
bitPath (T.PCons a b) = (++) <$> bitPath a <*> bitPath b
bitPath _ = Nothing

-- | Drop echoed bit literals; keep lets / user calls / lists around the quantum payload.
quantumArmExpr :: [Bool] -> T.Expr -> Comp T.Expr
quantumArmExpr path = \case
  T.ELetExpr binds body -> T.ELetExpr binds <$> quantumArmExpr path body
  T.ELeftExpr (T.PTuple [bs, q])
    | bitPath bs == Just path -> pure (T.ELeftExpr q)
    | otherwise -> throwC (InvalidCaseError "bit constants in arm must match path")
  T.ELeftExpr le -> do
    let (lits, rest) = peelLits le
    unless (null lits || lits == path) $
      throwC (InvalidCaseError "bit constants in arm must match path")
    case rest of
      T.PNil -> throwC (InvalidCaseError "arm has no quantum payload")
      _ -> pure (T.ELeftExpr rest)
  T.ECase {} -> throwC (CompileBugError "nested case in arm that didn't get flattened")

peelLits :: T.LeftExpr -> ([Bool], T.LeftExpr)
peelLits (T.PCons a b)
  | Just [x] <- bitPath a = let (xs, rest) = peelLits b in (x : xs, rest)
  | otherwise = ([], T.PCons a b)
peelLits other = ([], other)

-- | Compile one arm and restore the outer state, keeping only its unitary.
ghost :: DeclMap -> T.Expr -> Comp (QOp, Maybe [Int], Value)
ghost decls expr = do
  s0 <- get
  modify $ \s -> s {csPending = [], csSteps = []}
  val <- compileExpr decls expr
  pending <- gets csPending
  steps <- reverse <$> gets csSteps
  n <- widthOfRegister
  put s0
  case (pending, steps) of
    (gs, []) -> pure (composeFull n gs, Nothing, val)
    ([], [Unitary u]) -> pure (u, Nothing, val)
    ([], [Unitary u, Measure ws]) -> pure (u, Just ws, val)
    ([], [Measure ws]) -> pure (Id n, Just ws, val)
    _ -> throwC (CompileBugError ("unexpected steps in arm: " ++ show steps))

------------------------------------------------------------------------
-- Patterns
------------------------------------------------------------------------

bindPattern :: T.Pattern -> Value -> Comp ()
bindPattern pat val = case pat of
  T.PNoArg -> throwC (InvalidPatternError "PNoArg in let binding")
  T.PLeftExpr le -> bindLeft le val

bindLeft :: T.LeftExpr -> Value -> Comp ()
bindLeft le val = case (le, val) of
  (T.PVar name, v) -> bindName name v
  (T.PNil, VWires []) -> pure ()
  (T.PNil, VBits []) -> pure ()
  (T.PNil, _) -> throwC (InvalidPatternError "[] pattern matched non-empty value")
  (T.PCons p ps, VWires (w : ws)) -> do
    bindLeft p (VWires [w])
    bindLeft ps (VWires ws)
  (T.PCons p ps, VBits (b : bs)) -> do
    bindLeft p (VBits [b])
    bindLeft ps (VBits bs)
  (T.PCons {}, _) -> throwC (InvalidPatternError "cons pattern arity mismatch")
  (T.PTuple ps, VTuple vs) -> bindTupleValues ps vs
  (T.PTuple ps, VWires ws) -> bindTupleWires ps ws
  (T.PTuple {}, _) -> throwC (InvalidPatternError "tuple pattern arity mismatch")
  (T.PDataType {}, _) -> throwC (InvalidPatternError "literal patterns in let bindings")
  (_, _) -> throwC (InvalidPatternError "function patterns in let bindings")

bindTupleValues :: [T.LeftExpr] -> [Value] -> Comp ()
bindTupleValues [] [] = pure ()
bindTupleValues (p : ps) (v : vs) = bindLeft p v >> bindTupleValues ps vs
bindTupleValues _ _ = throwC (InvalidPatternError "tuple pattern arity mismatch")

bindTupleWires :: [T.LeftExpr] -> [Int] -> Comp ()
bindTupleWires [] [] = pure ()
bindTupleWires (p : ps) ws = case p of
  T.PVar name ->
    case ws of
      (w : rest) -> bindName name (VWires [w]) >> bindTupleWires ps rest
      [] -> throwC (InvalidPatternError "tuple pattern arity mismatch")
  T.PCons {} -> unsupported "nested cons in tuple pattern"
  _ -> throwC (CompileBugError ("unsupported tuple pattern element: " ++ show p))
bindTupleWires [] (_ : _) = throwC (InvalidPatternError "tuple pattern arity mismatch")
