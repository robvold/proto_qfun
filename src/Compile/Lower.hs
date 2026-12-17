-- | Straight-line lowering of typed expressions to HQP steps.
module Compile.Lower (
  compileExpr,
) where

import Control.Monad (unless, when, void)
import Control.Monad.State (get, gets, modify, put)
import qualified Data.Map as Map
import Data.List (elemIndex)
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
    notSupportedYet,
  )
import HQP.QOp.Syntax (QOp (..), Step (..), (>:))
import qualified TypedAST as T
import Types (Bit (..))
import TypeCheck.Helpers (builtins)

------------------------------------------------------------------------
-- Expressions
------------------------------------------------------------------------

compileExpr :: DeclMap -> T.Expr -> Comp Value
compileExpr decls expr = case expr of
  T.ELetExpr (pat, rhs) body -> do
    val <- compileExpr decls rhs
    bindPattern pat val
    compileExpr decls body
  T.ECase scrut arm0 arm1 -> compileCase decls scrut arm0 arm1
  T.ELeftExpr le -> compileLeft decls le

compileLeft :: DeclMap -> T.LeftExpr -> Comp Value
compileLeft decls lExpr = case lExpr of
  T.PVar name ->
    gets (Map.lookup name . csEnv) >>= \case
      Just v' -> pure v'
      Nothing -> throwC (UnboundVariableError name)
  T.PQinit n -> do
    have <- gets csWidth
    case have of
      Just _ -> notSupportedYet "multiple qinit"
      Nothing -> do
        modify $ \s -> s {csWidth = Just (fromInteger n)}
        pure (VWires [0 .. fromInteger n - 1])
  T.PDataType (T.LitBit _) ->
    gets csLit >>= \case
      Just _ -> pure (VWires [])
      Nothing -> throwC (LiteralError "bare bit literals outside bit-case")
  T.PNil -> pure $ VWires []
  T.PCons a b -> do
    VWires xs <- compileLeft decls a
    VWires ys <- compileLeft decls b
    pure (VWires (xs ++ ys))
  T.PTuple xs -> do
    ws <- traverse (compileLeft decls) xs
    pure (VWires [w | VWires vs <- ws, w <- vs])
  T.PBuiltin b arg -> compileBuiltin decls b arg
  T.PAppFunctionNoArg name -> callUserNoArg decls name
  T.PAppFunction name arg -> compileApp decls name arg
  T.PLift name arg -> compileApp (withBuiltin name decls) name arg
  T.PCtrl _ _ -> notSupportedYet "ctrl"
  T.PUncall name arg -> do
    let decls' = withBuiltin name decls
    VWires argWs <- compileLeft decls' arg
    saved <- gets csPending
    stripPending
    VWires wOrderFunc <- callUser decls' name (VWires argWs) --gets result order
    restorePending saved
    order <- wirePerm argWs wOrderFunc
    let argInv = map (argWs !!) (invertPerm order)
    stripPending
    void $ callUser decls' name (VWires argInv) -- add gates to the state, ignore wire-order
    ops <- gets csPending
    restorePending saved
    unless (null ops) $
      emitGate (Adjoint (foldl1 (>:) ops))
    pure (VWires argInv)
    where
      stripPending = modify $ \s -> s {csPending = []}
      restorePending ops = modify $ \s -> s {csPending = ops}
      wirePerm argWs got =
        maybe (throwC (CompileBugError "uncall wires are not a permutation")) pure
          (traverse (`elemIndex` argWs) got)


withBuiltin :: T.Identifier -> DeclMap -> DeclMap
withBuiltin name decls = case Map.lookup name builtins of
  Just (_, b) | b /= T.BMeas && b /= T.BMeasure ->
    Map.insert name (builtinDecl name b) decls
  _ -> decls

  
builtinDecl :: T.Identifier -> T.Builtin -> T.Decl
builtinDecl fName b =
  T.Decl
    fName
    (T.TReversibleFunction (T.TPrim T.TQubit) (T.TPrim T.TQubit))
    (T.PLeftExpr (T.PVar "_q"))
    (T.ELeftExpr (T.PBuiltin b (T.PVar "_q")))


compileBuiltin :: DeclMap -> T.Builtin -> T.LeftExpr -> Comp Value
compileBuiltin decls b arg = case b of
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
  T.BNot -> gate1q X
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
          emitGate (at1 n w g)
          pure $ VWires [w]
        _ -> throwC (InvalidOpError (name ++ " expects 1 qubit(s), got " ++ show (length ws)))
    cnot = do
      VWires ws <- compileLeft decls arg
      case ws of
        [c, t] -> do
          when (c == t) $ throwC (InvalidOpError $ name ++ " control and target are the same wire")
          n <- widthOfRegister
          emitGate (cxAt n c t)
          pure $ VWires [c, t]
        _ -> throwC (InvalidOpError (name ++ " expects 2 qubit(s), got " ++ show (length ws)))
    ccx = do
      VWires ws <- compileLeft decls arg
      case ws of
        [c0, c1, t] -> do
          when (c0 == t || c1 == t || c0 == c1) $
            throwC (InvalidOpError $ name ++ " control and target are the same wire")
          n <- widthOfRegister
          emitGate (ccxAt n c0 c1 t)
          pure $ VWires [c0, c1, t]
        _ -> throwC (InvalidOpError (name ++ " expects 3 qubit(s), got " ++ show (length ws)))

compileApp :: DeclMap -> T.Identifier -> T.LeftExpr -> Comp Value
compileApp decls name arg = do
  argVal <- compileLeft decls arg
  callUser decls name argVal


withFreshEnv :: Comp a -> Comp a
withFreshEnv m = do
  env0 <- gets csEnv
  modify $ \s -> s {csEnv = Map.empty}
  result <- m
  modify $ \s -> s {csEnv = env0}
  pure result

callUserNoArg :: DeclMap -> T.Identifier -> Comp Value
callUserNoArg decls name = case Map.lookup name decls of
  Nothing -> throwC (UnknownFunctionError name)
  Just decl -> case T.declParam decl of
    T.PNoArg -> withFreshEnv $ compileExpr decls (T.declRhs decl)
    T.PLeftExpr _ ->
      throwC (FunctionArityError (T.declIdentifier decl) "expected 1 argument, got none")

callUser :: DeclMap -> T.Identifier -> Value -> Comp Value
callUser decls name argVal =
  case Map.lookup name decls of
    Nothing -> throwC (UnknownFunctionError name)
    Just decl -> case T.declParam decl of
      T.PLeftExpr pat ->
        withFreshEnv $ do
          bindLeft pat argVal
          compileExpr decls (T.declRhs decl)
      T.PNoArg ->
        throwC (FunctionArityError name "expected no arguments, got 1")


measureWires :: [Int] -> Comp Value
measureWires ws = do
  flushPending
  emitStep (Measure ws)
  pure $ VWires ws

------------------------------------------------------------------------
-- Case compilation
------------------------------------------------------------------------

compileCase :: DeclMap -> T.Expr -> T.Expr -> T.Expr -> Comp Value
compileCase decls scrut arm0 arm1 = do
  VWires ws <- compileExpr decls scrut
  w <- case ws of
    [wire] -> pure wire
    _ -> throwC (InvalidCaseError "case scrutinee must be a single bit wire")
  (b0, body0) <- stripBitExpr arm0
  (b1, body1) <- stripBitExpr arm1
  when (b0 == b1) $
    throwC (InvalidCaseError "arms disagree on the scrutinee flip")
  (steps0, got0) <- compileArm decls w (Bit False) body0
  (steps1, got1) <- compileArm decls w (Bit True) body1
  n <- widthOfRegister
  when (sort got0 /= sort got1) $
    throwC (InvalidCaseError "case arms return different wires")
  let unloc i = if i >= w then i + 1 else i
      flipBit = b0 == Bit True
      p = [maybe i id (lookup i (zip got0 got1)) | i <- [0 .. n - 2]]
      steps1' = steps1 ++ [Unitary (Permute p) | p /= [0 .. n - 2]]
      (u0First, segs0) = splitAtMeasures (n - 1) unloc steps0
      (u1First, segs1) = splitAtMeasures (n - 1) unloc steps1'
  when (map fst segs0 /= map fst segs1) $
    throwC (InvalidCaseError "case arms measure different wires")
  emitBranch n w u0First u1First
  mapM_
    (\((ms, u0), (_, u1)) -> do
        flushPending
        emitStep (Measure ms)
        emitBranch n w u0 u1)
    (zip segs0 segs1)
  when flipBit $ emitGate (at1 n w X)
  pure (VWires (w : map unloc got0))
 
compileBits :: DeclMap -> [Int] -> [(T.LeftExpr, T.Expr)] -> Comp Value
compileBits _ [] _ = throwC (InvalidCaseError "empty case")
compileBits decls (w : rest) arms = compileOneCase decls w rest arms

compileOneCase :: DeclMap -> Int -> [Int] -> [(T.LeftExpr, T.Expr)] -> Comp Value
compileOneCase decls w rest arms = do
  stripped <- mapM stripArm arms
  (leaf0, tails0) <- armWithPatBit (Bit False) stripped
  (leaf1, tails1) <- armWithPatBit (Bit True) stripped
  (f0, g0, s0, meas0, got0) <- compileArm decls w rest (Bit False, leaf0) tails0
  (f1, g1, s1, meas1, got1) <- compileArm decls w rest (Bit True, leaf1) tails1
  when (f0 /= f1) $ throwC (InvalidCaseError "arms disagree on the scrutinee flip")
  n <- widthOfRegister
  when (sort got0 /= sort got1) $
    throwC (InvalidCaseError "case arms return different wires")
  let p  = [maybe i id (lookup i (zip got0 got1)) | i <- [0..n-2]]
      u0 = foldArm n g0 s0
      u1 = foldArm n (g1 ++ [Permute p | p /= [0..n-2]]) s1
      bothIdle = u0 == Id (n - 1) && u1 == Id (n - 1)
      front = w : [i | i <- [0 .. n - 1], i /= w] -- move the scrutinee wire to the front
      circuit
        | bothIdle = Id n
        | w == 0 = DirectSum u0 u1
        | otherwise = Permute front >: DirectSum u0 u1 >: Permute (invertPerm front)
  unless bothIdle $ emitGate circuit
  when f0 $ emitGate (at1 n w X)
  when (meas0 /= meas1) $
    throwC (InvalidCaseError "case arms measure different wires")
  unless (null meas0) $ do
    flushPending
    mapM_ (emitStep . Measure) (reverse meas0)
  pure (VWires (w : map unloc got0))
  where 
    unloc i = if i >= w then i + 1 else i
    foldArm n gs st =
      case (reverse [u | Unitary u <- st]) ++ gs of
        [] -> Id (n - 1)
        p : ps -> foldl (>:) p ps

armWithPatBit :: Bit -> [(Bit, Bit, Maybe T.LeftExpr, T.Expr)] -> Comp (Bit, [(Maybe T.LeftExpr, T.Expr)])
armWithPatBit bit rows = case [(leafBit, tailPat, e) | (patBit, leafBit, tailPat, e) <- rows, patBit == bit] of
  [] -> throwC (InvalidCaseError "case needs a 0 arm and a 1 arm")
  first : rest ->
    let rows' = first : rest -- rows with correct pattern bit
        (strippedLeafBit, _, _) = first
     in if all (\(l, _, _) -> l == strippedLeafBit) rows'
          then pure (strippedLeafBit, [(tailPat, e) | (_, tailPat, e) <- rows'])
          else throwC (InvalidCaseError "scrutinee bit differs inside one arm") 
          -- Allowed by TC, but not here due to difficulties in compiling


compileArm :: DeclMap -> Int -> [Int] -> (Bit, Bit) -> [(Maybe T.LeftExpr, T.Expr)] -> Comp (Bool, [QOp], [Step], [[Int]], [Int])
compileArm decls w rest (bit, leaf) tails = do
  s0 <- get
  n <- widthOfRegister
  modify $ \s -> s
    {csPending = [], csLit = Just (w, bit), csWidth = Just (n - 1)}
  shiftWires w
  VWires got <- compileTail decls (map loc rest) tails
  s1 <- get
  put s0
  let steps = take (length (csSteps s1) - length (csSteps s0)) (csSteps s1)
  pure (leaf /= bit, csPending s1, steps, [map unloc ws | Measure ws <- steps], got)
  where 
    shiftWires wireNum = modify $ \s ->
      s {csEnv = Map.map (go wireNum) (csEnv s)}
    go wireNum (VWires xs) =
      VWires [if i > wireNum then i - 1 else i | i <- xs, i /= wireNum]
    loc i = if i > w then i - 1 else i -- localize the wires to new wire numbers
    unloc i = if i >= w then i + 1 else i -- unlocalize the wires

compileTail :: DeclMap -> [Int] -> [(Maybe T.LeftExpr, T.Expr)] -> Comp Value
compileTail decls _ [(Nothing, body)] =
  compileExpr decls body
compileTail decls rest [(Just tp, body)] | allVars tp = do
  bindLeft tp (VWires rest)
  compileExpr decls body
  where 
    allVars (T.PVar _) = True
    allVars T.PNil = True
    allVars (T.PCons a b) = allVars a && allVars b
    allVars _ = False
compileTail decls rest rows = do
  modify $ \s -> s {csLit = Nothing}
  compileBits decls rest [(maybe T.PNil id tailPat, body) | (tailPat, body) <- rows]

-- stripArm strips a bit-literal from the pattern and the leaf-expression 
stripArm :: (T.LeftExpr, T.Expr) -> Comp (Bit, Bit, Maybe T.LeftExpr, T.Expr)
stripArm (pat, body) = case stripBitPattern pat of
  Nothing -> throwC (InvalidCaseError "case arm pattern is not a bit")
  Just (patBit, T.PNil) -> do
    (leaf, body') <- stripBitExpr body
    pure (patBit, leaf, Nothing, body')
  Just (patBit, rest) -> do
    (leaf, body') <- stripBitExpr body
    pure (patBit, leaf, Just rest, body')

stripBitExpr :: T.Expr -> Comp (Bit, T.Expr)
stripBitExpr (T.ELetExpr binding body) = do
  (b, body') <- stripBitExpr body
  pure (b, T.ELetExpr binding body')
stripBitExpr (T.ECase scrut arm0 arm1) = do
  (b0, arm0') <- stripBitExpr arm0
  (b1, arm1') <- stripBitExpr arm1
  if b0 == b1
    then pure (b0, T.ECase scrut arm0' arm1')
    else throwC (InvalidCaseError "scrutinee bit differs inside one arm")
stripBitExpr (T.ELeftExpr le) = case stripBitPattern le of
  Just (b, rest) -> pure (b, T.ELeftExpr rest)
  Nothing -> throwC (InvalidCaseError "case arm does not start with the scrutinee bit")

stripBitPattern :: T.LeftExpr -> Maybe (Bit, T.LeftExpr)
stripBitPattern (T.PDataType (T.LitBit b)) = Just (b, T.PNil)
stripBitPattern (T.PCons (T.PDataType (T.LitBit b)) rest) = Just (b, rest)
stripBitPattern (T.PCons a rest) = case stripBitPattern a of
  Just (b, T.PNil) -> Just (b, rest)
  Just (b, a') -> Just (b, T.PCons a' rest)
  Nothing -> fmap (\(b, rest') -> (b, T.PCons a rest')) (stripBitPattern rest)
stripBitPattern (T.PTuple xs) = fmap (\(b, xs') -> (b, T.PTuple xs')) (tupleHelper xs)
  where
    tupleHelper [] = Nothing
    tupleHelper (y : ys) = case stripBitPattern y of
      Just (b, T.PNil) -> Just (b, ys)
      Just (b, y') -> Just (b, y' : ys)
      Nothing -> fmap (\(b, ys') -> (b, y : ys')) (tupleHelper ys)
stripBitPattern _ = Nothing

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
  T.PCons {} -> notSupportedYet "nested cons in tuple pattern"
  T.PTuple {} -> notSupportedYet "nested tuple in tuple pattern"
  _ -> throwC (CompileBugError ("unsupported tuple pattern element: " ++ show p))
bindTupleWires [] (_ : _) = throwC (InvalidPatternError "tuple pattern arity mismatch")
