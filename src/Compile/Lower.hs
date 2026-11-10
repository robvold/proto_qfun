-- | Straight-line lowering of typed expressions to HQP steps.
module Compile.Lower (
  compileExpr,
) where

import Control.Monad (unless, when)
import Control.Monad.State (get, gets, modify, put)
import qualified Data.Map as Map
import Data.List (sort)
import Compile.Error (CompileError (..))
import Compile.Helpers (at1, cxAt, ccxAt, invertPerm)
import Compile.Monad
  ( Comp,
    CompState (..),
    DeclMap,
    Value (..),
    bindName,
    emitGate,
    emitStep,
    flushPending,
    widthOfRegister,
    throwC,
    unsupported,
  )
import HQP.QOp.Syntax (QOp (..), Step (..), (>:))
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
  T.PDataType (T.LitNat _) ->
    throwC (UnsupportedError "numbers are only the qinit argument")
  T.PDataType (T.LitBit b) ->
    gets csLit >>= \case
      Just (w, patBit) -> do
        when (b /= patBit) $ modify $ \s -> s {csFlip = True}
        pure (VWires [w])
      Nothing -> throwC (UnsupportedError "bare bit literals outside bit-case")
  T.PNil -> pure $ VWires []
  T.PCons a b -> do
    VWires xs <- compileLeft decls a
    VWires ys <- compileLeft decls b
    pure (VWires (xs ++ ys))
  T.PTuple xs -> do
    ws <- traverse (compileLeft decls) xs
    pure (VWires [w | VWires vs <- ws, w <- vs])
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
  T.BQinit -> case arg of
    T.PDataType (T.LitNat n) -> do
      let width = natToInt n
      have <- gets csWidth
      case have of
        Just _ -> unsupported "multiple qinit (single register only for now)"
        Nothing -> do
          modify $ \s -> s {csWidth = Just width}
          pure (VWires [0 .. width - 1])
    _ -> throwC (InvalidOpError "qinit expects a number")
  T.BH -> gate1q H
  T.BX -> gate1q X
  T.BY -> gate1q Y
  T.BZ -> gate1q Z
  T.BS -> gate1q (R Z (1 / 2))
  T.BT -> gate1q (R Z (1 / 4))
  T.BI -> do -- I is a no-op
    VWires ws <- compileLeft decls arg
    case ws of
      [_] -> pure $ VWires ws
      _ -> throwC (InvalidOpError ("I expects 1 qubit(s), got " ++ show (length ws)))
  T.BCNOT -> cnot
  T.BToffoli -> ccx
  T.BMeas -> do
    VWires ws <- compileLeft decls arg
    case ws of
      [w] -> measureWires [w]
      _ -> throwC (InvalidOpError ("meas expects 1 qubit(s), got " ++ show (length ws)))
  T.BMeasure -> do
    VWires ws <- compileLeft decls arg
    when (null ws) $ throwC (InvalidOpError "measure of empty register")
    measureWires ws
  where
    name = show b
    gate1q g = do
      VWires ws <- compileLeft decls arg
      case ws of
        [w] -> do
          n <- widthOfRegister
          w' <- payloadPos w
          emitGate (at1 n w' g)
          pure $ VWires [w]
        _ -> throwC (InvalidOpError (name ++ " expects 1 qubit(s), got " ++ show (length ws)))
    cnot = do
      VWires ws <- compileLeft decls arg
      case ws of
        [c, t] -> do
          when (c == t) $ throwC (InvalidOpError $ name ++ " control and target are the same wire")
          n <- widthOfRegister
          c' <- payloadPos c
          t' <- payloadPos t
          emitGate (cxAt n c' t')
          pure $ VWires [c, t]
        _ -> throwC (InvalidOpError (name ++ " expects 2 qubit(s), got " ++ show (length ws)))
    ccx = do
      VWires ws <- compileLeft decls arg
      case ws of
        [c0, c1, t] -> do
          when (c0 == t || c1 == t || c0 == c1) $
            throwC (InvalidOpError $ name ++ " control and target are the same wire")
          n <- widthOfRegister
          c0' <- payloadPos c0
          c1' <- payloadPos c1
          t' <- payloadPos t
          emitGate (ccxAt n c0' c1' t')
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
  pure $ VWires ws

------------------------------------------------------------------------
-- Case compilation
------------------------------------------------------------------------

compileCase :: DeclMap -> T.Expr -> [(T.LeftExpr, T.Expr)] -> Comp Value
compileCase decls scrut arms = do
  VWires ws <- compileExpr decls scrut
  case ws of
    [w] -> compileOneCase decls w arms
    w : _ -> compileOneCase decls w (split w arms)
    [] -> throwC (CompileBugError "empty case")

compileOneCase :: DeclMap -> Int -> [(T.LeftExpr, T.Expr)] -> Comp Value
compileOneCase decls w arms = do
  compiled <- mapM oneArm arms
  n <- widthOfRegister
  (_, f0, steps0, gates0, wires) <- one compiled (Bit False)
  (_, f1, steps1, gates1, _) <- one compiled (Bit True)
  when (f0 /= f1) $ throwC (CompileBugError "arms disagree on the scrutinee flip")
  let u0 = armOp n gates0 steps0
      u1 = armOp n gates1 steps1
      front = w : [i | i <- [0 .. n - 1], i /= w]
      bothIdle = u0 == Id (n - 1) && u1 == Id (n - 1)
      circuit
        | bothIdle = Id n
        | w == 0 = DirectSum u0 u1
        | otherwise = Permute front >: DirectSum u0 u1 >: Permute (invertPerm front)
  unless bothIdle $ emitGate circuit
  when f0 $ emitGate (at1 n w X)
  let meas st = [ws | Measure ws <- st]
  when (meas steps0 /= meas steps1) $
    throwC (MeasurementError "case arms measure different wires") 
  unless (null (meas steps0)) $ do
    flushPending
    mapM_ (emitStep . Measure) (reverse (meas steps0))
  pure (VWires wires)
  where
    one compiled bit =
      case filter (\(b, _, _, _, _) -> b == bit) compiled of
        [arm] -> pure arm
        _ -> throwC (InvalidCaseError "case needs a 0 arm and a 1 arm")
    armOp n gs st =
      case (reverse [u | Unitary u <- st]) ++ gs of
        [] -> Id (n - 1)
        p : ps -> foldl (>:) p ps
    oneArm (pat, body) = do
      patBit <- case pat of
        T.PDataType (T.LitBit b) -> pure b
        _ -> throwC (InvalidPatternError "case arm pattern is not a bit")
      s0 <- get
      n <- widthOfRegister
      modify $ \s -> s
        { csPending = []
        , csLit = Just (w, patBit)
        , csFlip = False
        , csWidth = Just (n - 1)
        }
      val <- compileExpr decls body
      let VWires got = val
          loc i = if i > w then i - 1 else i
          srcs = map loc (filter (/= w) got)
          p0 = [0 .. n - 2]
          p = foldl place p0 (zip (sort srcs) srcs)
      when (n > 1 && p /= p0) $ emitGate (Permute p)
      s1 <- get
      put s0
      let steps = take (length (csSteps s1) - length (csSteps s0)) (csSteps s1)
      pure (patBit, csFlip s1, steps, csPending s1, sort got)
    place xs (i, v) = take i xs ++ [v] ++ drop (i + 1) xs


split :: Int -> [(T.LeftExpr, T.Expr)] -> [(T.LeftExpr, T.Expr)]
split _ _ = error "split is not implemented"


-- | Renumbers wirenumbers so gates are applied on the correct wire inside a case arm.
payloadPos :: Int -> Comp Int
payloadPos i =
  gets csLit >>= \case
    Just (w, _)
      | i == w -> throwC (CompileBugError "gate on the case control")
      | i > w -> pure (i - 1)
      | otherwise -> pure i
    Nothing -> pure i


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
  (T.PNil, _) -> throwC (InvalidPatternError "[] pattern matched non-empty value")
  (T.PCons p ps, VWires (w : ws)) -> 
    bindLeft p (VWires [w]) >> bindLeft ps (VWires ws)
  (T.PCons {}, _) -> throwC (InvalidPatternError "cons pattern arity mismatch")
  (T.PTuple ps, VWires ws) -> bindTupleWires ps ws
  (T.PDataType {}, _) -> throwC (InvalidPatternError "literal patterns in let bindings")
  (_, _) -> throwC (InvalidPatternError "function patterns in let bindings")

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
