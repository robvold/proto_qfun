-- | Straight-line lowering of typed expressions to HQP steps, plus bit-@case@
-- rewritten to DirectSum (Select).
module Compile.Lower (
  compileExpr,
) where

import Control.Monad (unless, when)
import Control.Monad.State (get, gets, modify, put)
import qualified Data.Map as Map
import Compile.Error (CompileError (..))
import Compile.Helpers (at1, composeFull, cxAt, dsSelect, ccxAt)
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
    registerWidth,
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
  T.PAppFunctionNoArg name -> compileAppNoArg decls name
  T.PAppFunction name arg -> compileApp decls name arg

compileAppNoArg :: DeclMap -> T.Identifier -> Comp Value
compileAppNoArg decls name =
  case Map.lookup name decls of
    Just d -> callUserNoArg decls d
    Nothing -> throwC (UnknownFunctionError name)

compileApp :: DeclMap -> T.Identifier -> T.LeftExpr -> Comp Value
compileApp decls name arg = case name of
  "qinit" -> do
    n <- expectNat "qinit" =<< compileLeft decls arg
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
      _ -> throwC (InvalidOpError ("I expects 1 qubit(s), got " ++ show (length ws)))
  "S" -> gate1q (R Z (1 / 2)) arg
  "T" -> gate1q (R Z (1 / 4)) arg
  "CNOT" -> cnot "CNOT"
  "CX"   -> cnot "CX"
  "toffoli" -> ccx "toffoli"
  "CCX"     -> ccx "CCX"
  "CCNOT"   -> ccx "CCNOT"
  "meas" -> do
    ws <- expectWires "meas" =<< compileLeft decls arg
    case ws of
      [w] -> measureWires [w]
      _ -> throwC (InvalidOpError ("meas expects 1 qubit(s), got " ++ show (length ws)))
  "measure" -> do
    ws <- expectWires "measure" =<< compileLeft decls arg
    when (null ws) $ throwC (InvalidOpError "measure of empty register")
    measureWires ws
  userDefinedFunc ->
    case Map.lookup userDefinedFunc decls of
      Just d -> callUser decls d arg
      Nothing -> throwC (UnknownFunctionError userDefinedFunc)
  where
    gate1q g a = do
      ws <- expectWires name =<< compileLeft decls a
      case ws of
        [w] -> do
          n <- registerWidth
          emitGate (at1 n w g)
          pure $ VWires [w]
        _ -> throwC (InvalidOpError (name ++ " expects 1 qubit(s), got " ++ show (length ws)))
    cnot gateName = do
      ws <- expectWires gateName =<< compileLeft decls arg
      case ws of
        [c, t] -> do
          when (c == t) $ throwC (InvalidOpError $ gateName ++" control and target are the same wire")
          n <- registerWidth
          emitGate (cxAt n c t)
          pure $ VWires [c, t]
        _ -> throwC (InvalidOpError (gateName++ " expects 2 qubit(s), got " ++ show (length ws)))
    ccx gateName = do
      ws <- expectWires gateName =<< compileLeft decls arg
      case ws of
        [c0, c1, t] -> do
          when (c0 == t || c1 == t || c0 == c1) $ throwC (InvalidOpError $ gateName ++ " control and target are the same wire")
          n <- registerWidth
          emitGate (ccxAt n c0 c1 t)
          pure $ VWires [c0, c1, t]
        _ -> throwC (InvalidOpError (gateName ++ " expects 3 qubit(s), got " ++ show (length ws)))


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
-- Bit-case -> DirectSum (Select)
------------------------------------------------------------------------
data CaseLeaf = CaseLeaf
  { leafOp :: QOp -- full-width arm unitary
  , leafMeasWires :: Maybe [Int]
  , leafVal :: Value -- quantum result of the arm (before wrapping control bits)
  }

-- | Compile a bit-case expression to a DirectSum (Select) operation.
-- Main case compilation function. 
compileBitCase :: DeclMap -> T.Expr -> [(T.LeftExpr, T.Expr)] -> Comp Value
compileBitCase decls scrut arms = do
  rows <- flattenCase decls [] [] (T.ECase scrut arms)
  case rows of
    [] -> throwC (InvalidCaseError "empty case")
    ((ctrls, _, _) : rest) -> do
      unless (all (\(cs, _, _) -> cs == ctrls) rest) $ -- Check that all arms have the same control bits
        unsupported "nested case arms must scrutinee the same bits in the same order"
      let k = length ctrls
      when (k == 0) $ throwC (InvalidCaseError "case scrutinee must be one or more bits")
      unless (length rows == 2 ^ k) $
        unsupported "incomplete bit-case (missing 0/1 arms)"
      let paths = map (\(_, p, _) -> p) rows -- Extract the bit paths from the flattened table
      unless (length (Map.fromList [(p, ()) | p <- paths]) == 2 ^ k) $
        unsupported "case on bits: duplicate or missing bit-path arms"
      leaves <- traverse (\(path, body) -> (path,) <$> classifyLeaf decls path body) [(p, e) | (_, p, e) <- rows]
      emitDirectSumCase ctrls leaves

-- | Flatten nested bit-@case@ and list patterns into @(control wires, bit path, leaf)@.
-- Flattens case to a table, where bit path is the key (pattern) and the leaf is the return of the case arms.
flattenCase :: DeclMap -> [Int] -> [Bool] -> T.Expr -> Comp [([Int], [Bool], T.Expr)]
flattenCase decls prefixWires prefixBits expr = case expr of
  T.ECase scrut arms -> do
    cs <- expectBits "case scrutinee" =<< compileExpr decls scrut
    when (null cs) $ throwC (InvalidCaseError "case scrutinee must be one or more bits")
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
        throwC (InvalidCaseError "case arm pattern width does not match scrutinee")
      flattenCase decls (prefixWires ++ cs) (prefixBits ++ path) body

-- | Extract the bit path from a pattern, encoding the path chosen from the different arms
-- of the case.
bitPathFromPat :: T.LeftExpr -> Comp [Bool]
bitPathFromPat le = case bitPath le of
  Just bs -> pure bs
  Nothing -> unsupported "case on non-bit patterns (bit literals or lists of bits only)"

-- | Extract the maybe bit path from a left expression, encoding the path chosen from the different arms
-- of the case.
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
      throwC (InvalidCaseError "bit constants in arm must match path")
    case rest of
      T.PNil ->
        throwC (InvalidCaseError "arm has no quantum payload")
      _ ->
        pure $ T.ELeftExpr rest
  T.ECase {} ->
    throwC (CompileBugError "leftover nested case after flatten")

checkBitLitsMatch :: [Bool] -> T.LeftExpr -> Comp ()
checkBitLitsMatch path le = case bitPath le of
  Just bs | bs == path -> pure ()
  _ ->
    throwC (InvalidCaseError "bit constants in arm must match path")

-- | Lower an arm with the real compiler (lets, lists, user functions, gates);
-- restore outer state so only the arm's unitary is harvested.
ghostCompileArm :: DeclMap -> T.Expr -> Comp CaseLeaf
ghostCompileArm decls expr = do
  s0 <- get
  modify $ \s -> s {csPending = [], csSteps = []}
  val <- compileExpr decls expr
  pending <- gets csPending
  steps <- reverse <$> gets csSteps
  n <- registerWidth
  put s0
  (u, mMeas) <- harvestArm n pending steps
  pure $ CaseLeaf u mMeas val

-- | Classify the result of a ghost-compiled arm, 
-- returning the unitary and the maybe measured wires.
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
    throwC (CompileBugError ("unexpected steps in arm: " ++ show steps))

-- | Split leading bit literals from a left expression, 
--returning the bit path and the remaining expression.
splitLeadingBitLits :: T.LeftExpr -> Comp ([Bool], T.LeftExpr)
splitLeadingBitLits (T.PCons a b) = case bitPath a of
  Just [x] -> do
    (xs, rest) <- splitLeadingBitLits b
    pure (x : xs, rest)
  _ -> pure ([], T.PCons a b)
splitLeadingBitLits other = pure ([], other)

-- | Emit a DirectSum operation for a bit-case. 
emitDirectSumCase :: [Int] -> [([Bool], CaseLeaf)] -> Comp Value
emitDirectSumCase ctrls leaves = case leaves of
  [] -> throwC (InvalidCaseError "empty case")
  ((_, first) : rest) -> do
    let measured = leafMeasWires first
    unless (all ((== measured) . leafMeasWires . snd) rest) $
      unsupported "mix of measure and non-measure case arms"
    n <- registerWidth
    let table = Map.fromList [(p, leafOp l) | (p, l) <- leaves]
    case dsSelect n ctrls table of
      Left err -> throwC err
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
  (T.PAppFunction {}, _) -> throwC (InvalidPatternError "function patterns in let bindings")
  (T.PAppFunctionNoArg {}, _) -> throwC (InvalidPatternError "function patterns in let bindings")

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
