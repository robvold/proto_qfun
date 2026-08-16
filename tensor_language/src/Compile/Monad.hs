module Compile.Monad (
  DeclMap,
  Value (..),
  CompState (..),
  Comp,
  emptyState,
  runComp,
  unsupported,
  emitGate,
  flushPending,
  emitStep,
  bindName,
  requireWidth,
  expectWires,
  expectBits,
  expectNat,
) where

import Control.Monad (unless, when)
import Control.Monad.State (StateT, evalStateT, gets, modify, lift)
import qualified Data.Map as Map
import Compile.Error (CompileError (..))
import HQP.QOp.Syntax (QOp, Step (..), (>:))
import qualified TypedAST as T

type DeclMap = Map.Map T.Identifier T.Decl

-- | Values bound to names in the program. Value for an expression while lowering.
-- What does this expr denote?” → wire indices / nats
data Value -- Compile time values.
  = VWires [Int]
  | VBits [Int] -- classical bits still identified with measured qubit wires
  | VNat Int
  | VTuple [Value]
  deriving (Eq, Show)

-- TODO: Maybe add the decleration map to the state?
data CompState = CompState
  { csEnv :: Map.Map T.Identifier Value -- local bindings
  , csWidth :: Maybe Int -- Size of quantum register
  , csPending :: [QOp] -- left-to-right gate order; flushed as one Unitary. Gates seen since the last step boundary, in program order. Not yet in an HQP Step
  , csSteps :: [Step] -- newest at head; reversed at end
  }

emptyState :: CompState
emptyState = CompState Map.empty Nothing [] []

-- | Same shape as @TC@: state over @Either@ errors.
type Comp a = StateT CompState (Either CompileError) a

runComp :: Comp a -> Either CompileError a
runComp m = evalStateT m emptyState

unsupported :: String -> Comp a
unsupported = lift . Left . UnsupportedError

-- | Adds a single qubit gate as a pending gate.
emitGate :: QOp -> Comp ()
emitGate g = modify $ \s -> s {csPending = csPending s ++ [g]}

-- | Flush any pending gates as a single Unitary step into a new step.
flushPending :: Comp ()
flushPending = do
  pending <- gets csPending
  unless (null pending) $ do
    let u = foldl1' (>:) pending
    emitStep (Unitary u)
    modify $ \s -> s {csPending = []}

emitStep :: Step -> Comp ()
emitStep step = modify $ \s -> s {csSteps = step : csSteps s}

-- | Left-fold a non-empty list with @f@ (like @foldl1@, but uses strict @foldl'@).
-- Used to compose pending gates left-to-right with @>:@. Crashes on [].
foldl1' :: (a -> a -> a) -> [a] -> a
foldl1' f (x : xs) = foldl' f x xs
foldl1' _ [] = error "foldl1': empty list"

-- | Bind a name to a value in the environment.
bindName :: T.Identifier -> Value -> Comp ()
bindName name v = do
  exists <- gets (Map.member name . csEnv)
  when exists $
    unsupported $
      "rebinding variable: " ++ name
  modify $ \s -> s {csEnv = Map.insert name v (csEnv s)}

-- | Require a width for the quantum register, used to check that the gate is applied to the correct number of qubits.
requireWidth :: Comp Int
requireWidth =
  gets csWidth >>= \case
    Just n -> pure n
    Nothing -> unsupported "gate used before qinit"

-- | Expect a value to be a list of qubit wires. String is context for error messages.
expectWires :: String -> Value -> Comp [Int]
expectWires _ (VWires ws) = pure ws
expectWires ctx other =
  unsupported $ ctx ++ ": expected qubit wire(s), got " ++ valueKind other

expectBits :: String -> Value -> Comp [Int]
expectBits _ (VBits bs) = pure bs
expectBits ctx other =
  unsupported $ ctx ++ ": expected bit(s), got " ++ valueKind other

expectNat :: String -> Value -> Comp Int
expectNat _ (VNat n) = pure n
expectNat ctx other =
  unsupported $ ctx ++ ": expected Nat, got " ++ valueKind other

valueKind :: Value -> String
valueKind = \case
  VWires _ -> "qubit wire(s)"
  VBits _ -> "bit(s)"
  VNat _ -> "Nat"
  VTuple _ -> "tuple"
