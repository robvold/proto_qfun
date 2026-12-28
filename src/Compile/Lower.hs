-- | Straight-line lowering of typed expressions to HQP steps.
module Compile.Lower (
  compileExpr,
) where

import Control.Monad (when)
import Control.Monad.State (get, gets, modify, put)
import qualified Data.Map as Map
import Data.List (sort)
import Compile.Error (CompileError (..))
import Compile.Helpers (at1, cxAt, ccxAt, embed, inputType)
import Compile.Monad
  ( Comp,
    CompState (..),
    DeclMap,
    Value (..),
    bindName,
    emitGate,
    emitBranch,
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
  T.ELetExpr (pat, rhs, ty) body -> do
    val <- compileExpr decls rhs
    bindPattern ty pat val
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
    pure (VWires [])
  T.PNil -> pure $ VWires []
  T.PCons a b -> do
    VWires xs <- compileLeft decls a
    VWires ys <- compileLeft decls b
    pure (VWires (xs ++ ys))
  T.PTuple xs -> do
    ws <- traverse (compileLeft decls) xs
    pure (VWires [w | VWires vs <- ws, w <- vs])
  T.PBuiltin b arg
    | b == T.BMeas || b == T.BMeasure -> compileBuiltin decls b arg
    | otherwise -> compileApp (withBuiltin (show b) decls) (show b) arg
  T.PAppFunctionNoArg name -> callUserNoArg decls name
  T.PAppFunction name arg -> compileApp decls name arg
  T.PLift name arg -> compileApp (withBuiltin name decls) name arg
  T.PCtrl name arg -> do
    let decls' = withBuiltin name decls
    VWires ws <- compileLeft decls' arg
    decl <- maybe (throwC (UnknownFunctionError name)) pure (Map.lookup name decls')
    ty <- maybe (throwC (FunctionArityError name "expected 1 argument")) pure (inputType (T.declType decl))
    let c = length ws - typeWidth ty
    u <- compileRevOp decls' decl
    n <- widthOfRegister
    emitGate (embed n ws (nestC c u))
    pure (VWires ws)
    where 
      nestC 0 op = op
      nestC k op = C (nestC (k - 1) op)

  T.PUncall name arg -> do
    let decls' = withBuiltin name decls
    VWires ws <- compileLeft decls' arg
    decl <- maybe (throwC (UnknownFunctionError name)) pure (Map.lookup name decls')
    u <- compileRevOp decls' decl
    n <- widthOfRegister
    emitGate (embed n ws (Adjoint u))
    pure (VWires ws)


withBuiltin :: T.Identifier -> DeclMap -> DeclMap
withBuiltin name decls = case Map.lookup name builtins of
  Just (_, b) | b /= T.BMeas && b /= T.BMeasure ->
    Map.insert name (builtinDecl name b) decls
  _ -> decls

  
builtinDecl :: T.Identifier -> T.Builtin -> T.Decl
builtinDecl fName b =
  T.Decl
    fName
    (T.TReversibleFunction ty ty)
    (T.PLeftExpr (T.PVar "_q"))
    (T.ELeftExpr (T.PBuiltin b (T.PVar "_q")))
  where
    qubit = T.TPrim T.TQubit
    ty = case b of
      T.BCNOT -> T.TVec qubit 2
      T.BToffoli -> T.TVec qubit 3
      T.BNot -> T.TPrim T.TBit
      _ -> qubit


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

-- | Compile a reversible declaration at its local width and append Permute(v).
compileRevOp :: DeclMap -> T.Decl -> Comp QOp
compileRevOp decls decl =
  case (inputType (T.declType decl), T.declParam decl) of
    (Just ty, T.PLeftExpr pat) -> do
      let m = typeWidth ty
      s0 <- get
      put s0 {csEnv = Map.empty, csWidth = Just m, csPending = [], csSteps = []}
      bindLeft ty pat [0 .. m - 1]
      VWires v <- compileRevBody decls (T.declRhs decl)
      flushPending
      steps <- gets csSteps
      put s0
      let us = [u | Unitary u <- reverse steps]
      pure (foldl (>:) (Id m) us >: Permute v)
    _ ->
      throwC (FunctionArityError (T.declIdentifier decl) "expected 1 argument")

-- | Builtin bodies are primitive gates; other reversible bodies lower normally.
compileRevBody :: DeclMap -> T.Expr -> Comp Value
compileRevBody decls (T.ELeftExpr (T.PBuiltin b arg))
  | b /= T.BMeas && b /= T.BMeasure = compileBuiltin decls b arg
compileRevBody decls rhs = compileExpr decls rhs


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
    Just decl -> case (inputType (T.declType decl), T.declParam decl, argVal) of
      (Just ty, T.PLeftExpr pat, VWires ws)
        | T.TReversibleFunction _ _ <- T.declType decl -> do
            u <- compileRevOp decls decl
            n <- widthOfRegister
            emitGate (embed n ws u)
            pure (VWires ws)
        | otherwise ->
            withFreshEnv $ do
              bindLeft ty pat ws
              compileExpr decls (T.declRhs decl)
      (_, T.PNoArg, _) ->
        throwC (FunctionArityError name "expected no arguments, got 1")
      _ ->
        throwC (FunctionArityError name "expected 1 argument, got none")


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
  (steps0, got0) <- compileArm decls w body0
  (steps1, got1) <- compileArm decls w body1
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


splitAtMeasures :: Int -> (Int -> Int) -> [Step] -> (QOp, [([Int], QOp)])
splitAtMeasures width unloc steps = go [] steps
  where
    foldOps [] = Id width
    foldOps (u : us) = foldl (>:) u us
    go acc [] = (foldOps (reverse acc), [])
    go acc (Unitary u : rest) = go (u : acc) rest
    go acc (Measure ws : rest) =
      let (nextU, tailSegs) = go [] rest
       in (foldOps (reverse acc), (map unloc ws, nextU) : tailSegs)
    go acc (_ : rest) = go acc rest


compileArm :: DeclMap -> Int -> T.Expr -> Comp ([Step], [Int])
compileArm decls w body = do
  s0 <- get
  n <- widthOfRegister
  modify $ \s -> s
    {csPending = [], csWidth = Just (n - 1)}
  shiftWires w
  VWires got <- compileExpr decls body
  flushPending
  s1 <- get
  put s0
  let steps = reverse $ take (length (csSteps s1) - length (csSteps s0)) (csSteps s1)
  pure (steps, got)  
  where 
    shiftWires wireNum = modify $ \s ->
      s {csEnv = Map.map (go wireNum) (csEnv s)}
    go wireNum (VWires xs) =
      VWires [if i > wireNum then i - 1 else i | i <- xs, i /= wireNum]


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

typeWidth :: T.TypeExpr -> Int
typeWidth (T.TPrim _) = 1
typeWidth (T.TVec t n) = fromInteger n * typeWidth t
typeWidth (T.TTuple ts) = sum (map typeWidth ts)

bindPattern :: T.TypeExpr -> T.Pattern -> Value -> Comp ()
bindPattern ty pat val = case (pat, val) of
  (T.PNoArg, _) -> throwC (InvalidPatternError "PNoArg in let binding")
  (T.PLeftExpr le, VWires ws) -> bindLeft ty le ws

bindLeft :: T.TypeExpr -> T.LeftExpr -> [Int] -> Comp ()
bindLeft ty le wireList
  | length wireList /= typeWidth ty =
      throwC (InvalidPatternError "pattern width mismatch")
  | otherwise = case (ty, le) of
      (_, T.PVar name) -> bindName name (VWires wireList)
      (T.TVec _ 0, T.PNil) -> pure ()
      (T.TVec t n, T.PCons p ps) ->
        let w = typeWidth t
         in bindLeft t p (take w wireList)
              >> bindLeft (T.TVec t (n - 1)) ps (drop w wireList)
      (T.TTuple ts, T.PTuple ps)
        | length ts == length ps -> bindTuple ts ps wireList
      (_, T.PDataType _) ->
        throwC (InvalidPatternError "literal patterns in let bindings")
      _ -> throwC (InvalidPatternError "pattern does not match its type")


bindTuple :: [T.TypeExpr] -> [T.LeftExpr] -> [Int] -> Comp ()
bindTuple [] [] [] = pure ()
bindTuple (t : ts) (p : ps) ws = do
  let n = typeWidth t
  bindLeft t p (take n ws)
  bindTuple ts ps (drop n ws)
bindTuple _ _ _ = throwC (InvalidPatternError "tuple pattern arity mismatch")