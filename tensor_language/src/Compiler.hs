-- | Lower typed tensor-language programs to HQP.
-- Phase 2: straight-line quantum (qinit, gates, let, measure); no case.
module Compiler (
  compile,
  CompileError (..),
) where

import Control.Monad (unless, when)
import Control.Monad.Except (Except, runExcept, throwError)
import Control.Monad.State (StateT, evalStateT, gets, modify)
import qualified Data.Map as Map
import HQP.QOp.Syntax
  ( QOp (..),
    Step (..),
    Program,
    (>:),
    (⊗),
  )
import qualified TypedAST as T
import Types (natToInt)

data CompileError
  = UnsupportedError String
  deriving (Eq)

instance Show CompileError where
  show (UnsupportedError msg) = "Unsupported: " ++ msg

-- | Compile a typed program to an HQP @Program@.
compile :: T.Program -> Either CompileError Program
compile prog = runExcept $ do
  let decls = Map.fromList [(T.declIdentifier d, d) | d <- T.programDecls prog]
  mainDecl <-
    maybe (throwError (UnsupportedError "missing main")) pure $
      Map.lookup "main" decls
  body <- entryBody decls mainDecl
  steps <- evalStateT (compileExpr decls body >> flushPending >> gets (reverse . csSteps)) emptyState
  pure steps

------------------------------------------------------------------------
-- Entry: nullary main, inline nullary user calls in the body spine
------------------------------------------------------------------------

-- | Require main to be a single nullary clause; returns its RHS after inlining.
entryBody :: DeclMap -> T.Decl -> Except CompileError T.Expr
entryBody decls decl = case T.declClauses decl of
  [T.FunClause {T.clauseParams = T.PNoArg, T.clauseRhs = rhs}] ->
    inlineNullaryApps decls rhs
  _ ->
    throwError $
      UnsupportedError "main (or entry) must be a single nullary clause"

-- | Inline nullary user functions (@f@ with no args) in expression position.
inlineNullaryApps :: DeclMap -> T.Expr -> Except CompileError T.Expr
inlineNullaryApps decls = goExpr
  where
    goExpr = \case
      T.ELetExpr binds body -> do
        binds' <- traverse (\(p, e) -> (p,) <$> goExpr e) binds
        T.ELetExpr binds' <$> goExpr body
      T.ECase {} ->
        throwError $ UnsupportedError "case (deferred measurement is Phase 3)"
      T.ELeftExpr (T.PAppFunctionNoArg name) -> inlineNullary name
      T.ELeftExpr le -> T.ELeftExpr <$> goLeft le

    inlineNullary name =
      case Map.lookup name decls of
        Just d ->
          case T.declClauses d of
            [T.FunClause {T.clauseParams = T.PNoArg, T.clauseRhs = rhs}] ->
              goExpr rhs
            _ ->
              throwError $
                UnsupportedError $
                  "cannot inline non-nullary or multi-clause function: " ++ name
        Nothing ->
          throwError $ UnsupportedError $ "unknown nullary function: " ++ name

    goLeft = \case
      T.PAppFunctionNoArg name ->
        -- Nested nullary in a left-expr position: inline, must yield a left-expr.
        inlineNullary name >>= \case
          T.ELeftExpr le -> goLeft le
          e ->
            throwError $
              UnsupportedError $
                "nullary " ++ name ++ " used where a left-expression is required: " ++ show e
      T.PAppFunction f arg -> T.PAppFunction f <$> goLeft arg
      T.PCons a b -> T.PCons <$> goLeft a <*> goLeft b
      T.PTuple xs -> T.PTuple <$> traverse goLeft xs
      other -> pure other

------------------------------------------------------------------------
-- Compiler state
------------------------------------------------------------------------

type DeclMap = Map.Map T.Identifier T.Decl

data Value
  = VWires [Int]
  | VNat Int
  deriving (Eq, Show)

data CompState = CompState
  { csEnv :: Map.Map T.Identifier Value
  , csWidth :: Maybe Int
  , csPending :: [QOp] -- left-to-right gate order; flushed as one Unitary
  , csSteps :: [Step] -- newest at head; reversed at end
  }

emptyState :: CompState
emptyState = CompState Map.empty Nothing [] []

type Comp a = StateT CompState (Except CompileError) a

------------------------------------------------------------------------
-- Expression compilation
------------------------------------------------------------------------

compileExpr :: DeclMap -> T.Expr -> Comp Value
compileExpr decls = \case
  T.ELetExpr binds body -> do
    mapM_ (compileBind decls) binds
    compileExpr decls body
  T.ECase {} ->
    unsupported "case (deferred measurement is Phase 3)"
  T.ELeftExpr le -> compileLeft decls le

compileBind :: DeclMap -> (T.Pattern, T.Expr) -> Comp ()
compileBind decls (pat, rhs) = do
  val <- compileExpr decls rhs
  bindPattern pat val

compileLeft :: DeclMap -> T.LeftExpr -> Comp Value
compileLeft decls = \case
  T.PVar name ->
    gets (Map.lookup name . csEnv) >>= \case
      Just v -> pure v
      Nothing -> unsupported $ "unbound variable: " ++ name
  T.PDataType (T.LitNat n) -> pure $ VNat (natToInt n)
  T.PDataType (T.LitBit _) ->
    unsupported "bit literals in quantum lowering"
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
    -- Should have been inlined; allow builtins with no args later if any.
    unsupported $ "nullary call not inlined: " ++ name
  T.PAppFunction name arg -> compileApp decls name arg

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
  _ ->
    case Map.lookup name decls of
      Just _ ->
        unsupported $
          "user function with arguments not inlined yet: " ++ name
      Nothing -> unsupported $ "unknown function: " ++ name
  where
    gate1q g a = do
      ws <- expectWires name =<< compileLeft decls a
      case ws of
        [w] -> do
          n <- requireWidth
          emitGate (at1 n w g)
          pure $ VWires [w]
        _ -> unsupported $ name ++ " expects a single qubit"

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
    -- ponytail: tuple elements are single qubits in current examples
    case ws of
      (w : rest) -> bindName name (VWires [w]) >> bindTuple ps rest
      [] -> unsupported "tuple pattern too long for value"
  T.PCons {} -> unsupported "nested cons in tuple pattern (use flat qubit vars)"
  _ -> unsupported $ "unsupported tuple pattern element: " ++ show p
bindTuple [] (_ : _) = unsupported "tuple pattern too short for value"

bindName :: T.Identifier -> Value -> Comp ()
bindName name v = do
  exists <- gets (Map.member name . csEnv)
  when exists $
    unsupported $
      "rebinding variable: " ++ name
  modify $ \s -> s {csEnv = Map.insert name v (csEnv s)}

------------------------------------------------------------------------
-- Unitary accumulate / flush
------------------------------------------------------------------------

emitGate :: QOp -> Comp ()
emitGate g = modify $ \s -> s {csPending = csPending s ++ [g]}

flushPending :: Comp ()
flushPending = do
  pending <- gets csPending
  unless (null pending) $ do
    let u = foldl1' (>:) pending
    emitStep (Unitary u)
    modify $ \s -> s {csPending = []}

emitStep :: Step -> Comp ()
emitStep step = modify $ \s -> s {csSteps = step : csSteps s}

foldl1' :: (a -> a -> a) -> [a] -> a
foldl1' f (x : xs) = foldl' f x xs
foldl1' _ [] = error "foldl1': empty list"

------------------------------------------------------------------------
-- Placement (same idea as HQP RepeaterProtocol)
------------------------------------------------------------------------

at1 :: Int -> Int -> QOp -> QOp
at1 n i g = Id i ⊗ g ⊗ Id (n - i - 1)

-- | Controlled-X with absolute control @s@ and target @t@.
cxAt :: Int -> Int -> Int -> QOp
cxAt n s t = cAt n X s t

cAt :: Int -> QOp -> Int -> Int -> QOp
cAt n op s t
  | s < t = Id s ⊗ C (Id (t - s - 1) ⊗ op) ⊗ Id (n - t - 1)
  | s > t =
      let hh = at1 n s H >: at1 n t H
       in hh >: (Id t ⊗ C (op ⊗ Id (s - t - 1)) ⊗ Id (n - s - 1)) >: hh
  | otherwise = Id n

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

unsupported :: String -> Comp a
unsupported = throwError . UnsupportedError

requireWidth :: Comp Int
requireWidth =
  gets csWidth >>= \case
    Just n -> pure n
    Nothing -> unsupported "gate used before qinit"

expectWires :: String -> Value -> Comp [Int]
expectWires _ (VWires ws) = pure ws
expectWires ctx (VNat _) =
  unsupported $ ctx ++ ": expected qubit wire(s), got Nat"

expectNat :: String -> Value -> Comp Int
expectNat _ (VNat n) = pure n
expectNat ctx (VWires _) =
  unsupported $ ctx ++ ": expected Nat, got qubit wire(s)"
