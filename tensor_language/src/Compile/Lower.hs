-- | Straight-line lowering of typed expressions to HQP steps.
-- Lowering: translating a higher-level representation into a lower-level one.
module Compile.Lower (
  compileExpr,
) where

import Control.Monad (when)
import Control.Monad.State (gets, modify)
import qualified Data.Map as Map
import Compile.Helpers (at1, cxAt)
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
    flushPending,
    requireWidth,
    unsupported,
  )
import HQP.QOp.Syntax (QOp (..), Step (..))
import qualified TypedAST as T
import Types (natToInt)

-- | Lower expr: emit HQP ops into state; return the expr’s denotation (Value)
compileExpr :: DeclMap -> T.Expr -> Comp Value
compileExpr decls expr = case expr of
  T.ELetExpr binds body -> do
    mapM_ (compileBind decls) binds
    compileExpr decls body
  T.ECase {} ->
    unsupported "case (deferred measurement is Phase 3)"
  T.ELeftExpr le -> compileLeft decls le

-- | Lower the RHS to a Value, then bind the pattern into csEnv.
compileBind :: DeclMap -> (T.Pattern, T.Expr) -> Comp ()
compileBind decls (pat, rhs) = do
  val <- compileExpr decls rhs
  bindPattern pat val

-- | Lower a left-expression to a Value.
compileLeft :: DeclMap -> T.LeftExpr -> Comp Value
compileLeft decls lExpr = case lExpr of
  T.PVar name -> do
    -- Look up the name in the environment to get the value bound to it.
    v <- gets (Map.lookup name . csEnv)
    case v of
      Just v' -> pure v' -- Found the value, return it.
      Nothing -> unsupported $ "unbound variable: " ++ name -- Not found, error.
  T.PDataType (T.LitNat n) -> pure $ VNat (natToInt n)
  T.PDataType (T.LitBit _) ->
    unsupported "bit literals in quantum lowering" -- TODO: Why not allowed?
  T.PNil -> pure $ VWires []
  T.PCons a b -> do
    xs <- expectWires "cons head" =<< compileLeft decls a
    ys <- expectWires "cons tail" =<< compileLeft decls b
    pure $ VWires (xs ++ ys)
  T.PTuple xs -> do
    parts <- traverse (compileLeft decls) xs
    wireChunks <- traverse (expectWires "tuple element") parts
    pure $ VWires (concat wireChunks)
  T.PAppFunctionNoArg name ->
    case Map.lookup name decls of
      Just d -> callNullary decls d
      Nothing -> unsupported $ "unknown nullary function: " ++ name
  T.PAppFunction name arg -> compileApp decls name arg

compileApp :: DeclMap -> T.Identifier -> T.LeftExpr -> Comp Value
compileApp decls name arg = case name of
  "qinit" -> do
    n <- expectNat "qinit" =<< compileLeft decls arg
    when (n < 0) $ unsupported "qinit with negative size"
    width <- gets csWidth
    case width of
      Just _ -> unsupported "multiple qinit (single register only for now)" -- TODO: Handle multiple qinit in the future!.
      Nothing -> do
        let wires = [0 .. n - 1]
        modify $ \s -> s {csWidth = Just n}
        pure $ VWires wires
  "H" -> gate1q H arg
  "X" -> gate1q X arg
  "Y" -> gate1q Y arg
  "Z" -> gate1q Z arg
  "I" -> do -- Identity gate, does nothing, therefore no need to emit a gate.
    ws <- expectWires "I" =<< compileLeft decls arg
    case ws of
      [_] -> pure $ VWires ws
      _ -> unsupported "I expects a single qubit"
  "S" -> gate1q (R Z (1 / 2)) arg
  "T" -> gate1q (R Z (1 / 4)) arg
  "CNOT" -> do
    ws <- expectWires "CNOT" =<< compileLeft decls arg
    case ws of
      [c, t] -> do
        when (c == t) $ unsupported "CNOT control and target are the same wire"
        n <- requireWidth
        emitGate (cxAt n c t)
        pure $ VWires [c, t]
      _ -> unsupported $ "CNOT expects 2 wires, got " ++ show (length ws)
  "meas" -> do
    ws <- expectWires "meas" =<< compileLeft decls arg
    case ws of
      [w] -> measureWires [w]
      _ -> unsupported "meas expects a single qubit"
  "measure" -> do
    ws <- expectWires "measure" =<< compileLeft decls arg
    when (null ws) $ unsupported "measure of empty register"
    measureWires ws
  userDefinedFunc ->
    case Map.lookup userDefinedFunc decls of
      Just d -> callUserFunction decls d arg
      Nothing -> unsupported $ "unknown function: " ++ userDefinedFunc
  where
    gate1q g a = do
      ws <- expectWires name =<< compileLeft decls a
      case ws of
        [w] -> do
          n <- requireWidth
          emitGate (at1 n w g)
          pure $ VWires [w]
        _ -> unsupported $ name ++ " expects a single qubit"

-- | Run a computation with an empty local env; restore the outer env afterward.
-- Pending gates and emitted steps are kept.
withFreshEnv :: Comp a -> Comp a
withFreshEnv m = do
  env0 <- gets csEnv
  modify $ \s -> s {csEnv = Map.empty}
  result <- m
  modify $ \s -> s {csEnv = env0}
  pure result

-- | Nullary user call: lower the clause RHS under a fresh env.
callNullary :: DeclMap -> T.Decl -> Comp Value
callNullary decls decl = case T.declClauses decl of
  [T.FunClause {T.clauseParams = T.PNoArg, T.clauseRhs = rhs}] ->
    withFreshEnv $ compileExpr decls rhs
  [T.FunClause {T.clauseParams = T.PLeftExpr {}}] ->
    unsupported $
      "function with arguments called with no arguments: " ++ T.declIdentifier decl
  _ ->
    unsupported $
      "cannot call multi-clause or empty function: " ++ T.declIdentifier decl

-- | Evaluate @arg@, bind the single clause’s parameter pattern, lower the body.
-- Local binders are scoped: outer @csEnv@ is restored afterward (steps/gates stay).
callUserFunction :: DeclMap -> T.Decl -> T.LeftExpr -> Comp Value
callUserFunction decls decl arg = case T.declClauses decl of
  [T.FunClause {T.clauseParams = T.PLeftExpr pat, T.clauseRhs = rhs}] -> do
    argVal <- compileLeft decls arg
    withFreshEnv $ do
      bindLeft pat argVal
      compileExpr decls rhs
  [T.FunClause {T.clauseParams = T.PNoArg}] ->
    unsupported $
      "nullary function applied to an argument: " ++ T.declIdentifier decl
  _ ->
    unsupported $
      "cannot call multi-clause or empty function: " ++ T.declIdentifier decl

measureWires :: [Int] -> Comp Value
measureWires ws = do
  flushPending
  emitStep (Measure ws)
  -- Bits are not used further in Phase 2 (no case); return empty placeholder.
  pure $ VWires []

------------------------------------------------------------------------
-- Patterns
------------------------------------------------------------------------

bindPattern :: T.Pattern -> Value -> Comp ()
bindPattern pat val = case pat of
  T.PNoArg ->
    unsupported "PNoArg in let binding"
  T.PLeftExpr le -> bindLeft le val

bindLeft :: T.LeftExpr -> Value -> Comp ()
bindLeft le val = case (le, val) of
  (T.PVar name, v) -> bindName name v
  (T.PNil, VWires []) -> pure ()
  (T.PNil, _) -> unsupported "[] pattern matched non-empty value"
  (T.PCons p ps, VWires (w : ws)) -> do
    bindLeft p (VWires [w])
    bindLeft ps (VWires ws)
  (T.PCons {}, _) ->
    unsupported "cons pattern arity mismatch"
  (T.PTuple ps, VWires ws) -> bindTuple ps ws
  (T.PTuple {}, VNat _) ->
    unsupported "tuple pattern matched Nat"
  (T.PDataType {}, _) ->
    unsupported "literal patterns in let bindings"
  (T.PAppFunction {}, _) ->
    unsupported "function patterns in let bindings"
  (T.PAppFunctionNoArg {}, _) ->
    unsupported "nullary function patterns in let bindings"

bindTuple :: [T.LeftExpr] -> [Int] -> Comp ()
bindTuple [] [] = pure ()
bindTuple (p : ps) ws = case p of
  T.PVar name ->
    -- ponytail: tuple elements are single qubits in current examples, so we can bind them directly.
    -- TODO: Handle nested tuples in the future!, and more complex patterns inside the tuples.
    case ws of
      (w : rest) -> bindName name (VWires [w]) >> bindTuple ps rest
      [] -> unsupported "tuple pattern too long for value"
  T.PCons {} -> unsupported "nested cons in tuple pattern (use flat qubit vars)"
  _ -> unsupported $ "unsupported tuple pattern element: " ++ show p
bindTuple [] (_ : _) = unsupported "tuple pattern too short for value"
