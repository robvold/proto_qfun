-- | Straight-line lowering of typed expressions to HQP steps, plus bit-@case@
-- rewritten to DirectSum (Select).
module Compile.Lower (
  compileExpr,
) where

import Control.Monad (unless, when)
import Control.Monad.State (get, gets, modify, put)
import qualified Data.Map as Map
import Compile.Helpers (at1, composeFull, cxAt, dsSelect)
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
    requireWidth,
    unsupported,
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
  T.ECase scrut arms -> compileBitCase decls scrut arms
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
      Nothing -> unsupported $ "unbound variable: " ++ name
  T.PDataType (T.LitNat n) -> pure $ VNat (natToInt n)
  T.PDataType (T.LitBit _) ->
    unsupported "bare bit literals outside bit-case"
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
        unsupported $
          "cons of mixed value kinds: " ++ show va ++ " and " ++ show vb
  T.PTuple xs -> VTuple <$> traverse (compileLeft decls) xs
  T.PAppFunctionNoArg name -> compileAppNoArg decls name
  T.PAppFunction name arg -> compileApp decls name arg

compileAppNoArg :: DeclMap -> T.Identifier -> Comp Value
compileAppNoArg decls name =
  case Map.lookup name decls of
    Just d -> callUserNoArg decls d
    Nothing -> unsupported $ "unknown nullary function: " ++ name

compileApp :: DeclMap -> T.Identifier -> T.LeftExpr -> Comp Value
compileApp decls name arg = case name of
  "qinit" -> do
    n <- expectNat "qinit" =<< compileLeft decls arg
    when (n < 0) $ unsupported "qinit with negative size"
    width <- gets csWidth
    case width of
      Just _ -> unsupported "multiple qinit (single register only for now)"
      Nothing -> do
        let wires = [0 .. n - 1]
        modify $ \s -> s {csWidth = Just n}
        pure $ VWires wires
  "H" -> gate1q H arg
  "X" -> gate1q X arg
  "Y" -> gate1q Y arg
  "Z" -> gate1q Z arg
  "I" -> do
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
      Just d -> callUser decls d arg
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
    unsupported $
      "function with arguments called with no arguments: " ++ T.declIdentifier decl
  _ ->
    unsupported $
      "cannot call multi-clause or empty function: " ++ T.declIdentifier decl

callUser :: DeclMap -> T.Decl -> T.LeftExpr -> Comp Value
callUser decls decl arg = case T.declClauses decl of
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
  pure $ VBits ws

------------------------------------------------------------------------
-- Bit-case → DirectSum (Select)
------------------------------------------------------------------------
 -- TODO: understand this code chapter
data CaseLeaf = CaseLeaf
  { leafOp :: QOp -- full-width arm unitary
  , leafMeasWires :: Maybe [Int]
  , leafVal :: Value -- quantum result of the arm (before wrapping control bits)
  }

compileBitCase :: DeclMap -> T.Expr -> [(T.LeftExpr, T.Expr)] -> Comp Value
compileBitCase decls scrut arms = do
  rows <- flattenCase decls [] [] (T.ECase scrut arms)
  case rows of
    [] -> unsupported "empty case"
    ((ctrls, _, _) : rest) -> do
      unless (all (\(cs, _, _) -> cs == ctrls) rest) $
        unsupported "nested case arms must scrutinee the same bits in the same order"
      let k = length ctrls
      when (k == 0) $ unsupported "case scrutinee must be one or more bits"
      unless (length rows == 2 ^ k) $
        unsupported "case on bits requires a complete table of 0/1 arms"
      let paths = map (\(_, p, _) -> p) rows
      unless (length (Map.fromList [(p, ()) | p <- paths]) == 2 ^ k) $
        unsupported "case on bits: duplicate or missing bit-path arms"
      leaves <- traverse (\(path, body) -> (path,) <$> classifyLeaf decls path body) [(p, e) | (_, p, e) <- rows]
      emitDirectSumCase ctrls leaves

-- | Flatten nested bit-@case@ and list patterns into @(control wires, bit path, leaf)@.
flattenCase :: DeclMap -> [Int] -> [Bool] -> T.Expr -> Comp [([Int], [Bool], T.Expr)]
flattenCase decls prefixWires prefixBits expr = case expr of
  T.ECase scrut arms -> do
    cs <- expectBits "case scrutinee" =<< compileExpr decls scrut
    when (null cs) $ unsupported "case scrutinee must be one or more bits"
    concat <$> traverse (flattenArm cs) arms
  T.ELetExpr binds body -> do
    rows <- flattenCase decls prefixWires prefixBits body
    pure [(w, p, T.ELetExpr binds e) | (w, p, e) <- rows]
  _ ->
    pure [(prefixWires, prefixBits, expr)]
  where
    flattenArm cs (pat, body) = do
      path <- bitPathFromPat pat
      unless (length path == length cs) $
        unsupported "case arm pattern width does not match scrutinee"
      flattenCase decls (prefixWires ++ cs) (prefixBits ++ path) body

bitPathFromPat :: T.LeftExpr -> Comp [Bool]
bitPathFromPat le = case bitPath le of
  Just bs -> pure bs
  Nothing -> unsupported "case arms must be bit literals or lists of bit literals"

bitPath :: T.LeftExpr -> Maybe [Bool]
bitPath (T.PDataType (T.LitBit (Bit b))) = Just [b]
bitPath T.PNil = Just []
bitPath (T.PCons a b) = do
  x <- bitPath a
  xs <- bitPath b
  pure (x ++ xs)
bitPath _ = Nothing

classifyLeaf :: DeclMap -> [Bool] -> T.Expr -> Comp CaseLeaf
classifyLeaf decls path expr = do
  qexpr <- quantumArmExpr path expr
  ghostCompileArm decls qexpr

-- | Drop echoed bit literals; keep lets / user calls / lists around the quantum payload.
quantumArmExpr :: [Bool] -> T.Expr -> Comp T.Expr
quantumArmExpr path = \case
  T.ELetExpr binds body -> do
    body' <- quantumArmExpr path body
    pure $ T.ELetExpr binds body'
  T.ELeftExpr (T.PTuple [bs, q]) -> do
    checkBitLitsMatch path bs
    pure $ T.ELeftExpr q
  T.ELeftExpr le -> do
    (lits, rest) <- splitLeadingBitLits le
    unless (null lits || lits == path) $
      unsupported "bit-case: bit constants in arm must match path"
    case rest of
      T.PNil ->
        unsupported "bit-case: arm has no quantum payload"
      _ ->
        pure $ T.ELeftExpr rest
  T.ECase {} ->
    unsupported "bit-case: leftover nested case after flatten"

checkBitLitsMatch :: [Bool] -> T.LeftExpr -> Comp ()
checkBitLitsMatch path le = case bitPath le of
  Just bs | bs == path -> pure ()
  _ ->
    unsupported $
      "bit-case: tuple bit constants must match arm path " ++ show path

-- | Lower an arm with the real compiler (lets, lists, user functions, gates);
-- restore outer state so only the arm's unitary is harvested.
ghostCompileArm :: DeclMap -> T.Expr -> Comp CaseLeaf
ghostCompileArm decls expr = do
  s0 <- get
  modify $ \s -> s {csPending = [], csSteps = []}
  val <- compileExpr decls expr
  pending <- gets csPending
  steps <- reverse <$> gets csSteps
  n <- requireWidth
  put s0
  (u, mMeas) <- harvestArm n pending steps
  pure $ CaseLeaf u mMeas val

harvestArm :: Int -> [QOp] -> [Step] -> Comp (QOp, Maybe [Int])
harvestArm n pending steps = case (pending, steps) of
  (gs, []) ->
    pure (composeFull n gs, Nothing)
  ([], [Unitary u]) ->
    pure (u, Nothing)
  ([], [Unitary u, Measure ws]) ->
    pure (u, Just ws)
  ([], [Measure ws]) ->
    pure (Id n, Just ws)
  _ ->
    unsupported $ "bit-case: unexpected steps in arm: " ++ show steps

splitLeadingBitLits :: T.LeftExpr -> Comp ([Bool], T.LeftExpr)
splitLeadingBitLits (T.PCons a b) = case bitPath a of
  Just [x] -> do
    (xs, rest) <- splitLeadingBitLits b
    pure (x : xs, rest)
  _ -> pure ([], T.PCons a b)
splitLeadingBitLits other = pure ([], other)

emitDirectSumCase :: [Int] -> [([Bool], CaseLeaf)] -> Comp Value
emitDirectSumCase ctrls leaves = case leaves of
  [] -> unsupported "bit-case: no arms"
  ((_, first) : rest) -> do
    let measured = leafMeasWires first
    unless (all ((== measured) . leafMeasWires . snd) rest) $
      unsupported "bit-case: mix of measure and non-measure arms"
    n <- requireWidth
    let table = Map.fromList [(p, leafOp l) | (p, l) <- leaves]
    case dsSelect n ctrls table of
      Left msg -> unsupported msg
      Right op -> emitGate op
    case measured of
      Nothing ->
        pure $ VTuple [VBits ctrls, leafVal first]
      Just ws -> do
        _ <- measureWires ws
        pure $ VBits (ctrls ++ ws)

------------------------------------------------------------------------
-- Patterns
------------------------------------------------------------------------

bindPattern :: T.Pattern -> Value -> Comp ()
bindPattern pat val = case pat of
  T.PNoArg -> unsupported "PNoArg in let binding"
  T.PLeftExpr le -> bindLeft le val

bindLeft :: T.LeftExpr -> Value -> Comp ()
bindLeft le val = case (le, val) of
  (T.PVar name, v) -> bindName name v
  (T.PNil, VWires []) -> pure ()
  (T.PNil, VBits []) -> pure ()
  (T.PNil, _) -> unsupported "[] pattern matched non-empty value"
  (T.PCons p ps, VWires (w : ws)) -> do
    bindLeft p (VWires [w])
    bindLeft ps (VWires ws)
  (T.PCons p ps, VBits (b : bs)) -> do
    bindLeft p (VBits [b])
    bindLeft ps (VBits bs)
  (T.PCons {}, _) -> unsupported "cons pattern arity mismatch"
  (T.PTuple ps, VTuple vs) -> bindTupleValues ps vs
  (T.PTuple ps, VWires ws) -> bindTupleWires ps ws
  (T.PTuple {}, _) -> unsupported "tuple pattern value mismatch"
  (T.PDataType {}, _) -> unsupported "literal patterns in let bindings"
  (T.PAppFunction {}, _) -> unsupported "function patterns in let bindings"
  (T.PAppFunctionNoArg {}, _) -> unsupported "nullary function patterns in let bindings"

bindTupleValues :: [T.LeftExpr] -> [Value] -> Comp ()
bindTupleValues [] [] = pure ()
bindTupleValues (p : ps) (v : vs) = bindLeft p v >> bindTupleValues ps vs
bindTupleValues _ _ = unsupported "tuple pattern arity mismatch"

bindTupleWires :: [T.LeftExpr] -> [Int] -> Comp ()
bindTupleWires [] [] = pure ()
bindTupleWires (p : ps) ws = case p of
  T.PVar name ->
    case ws of
      (w : rest) -> bindName name (VWires [w]) >> bindTupleWires ps rest
      [] -> unsupported "tuple pattern too long for value"
  T.PCons {} -> unsupported "nested cons in tuple pattern (use flat qubit vars)"
  _ -> unsupported $ "unsupported tuple pattern element: " ++ show p
bindTupleWires [] (_ : _) = unsupported "tuple pattern too short for value"
