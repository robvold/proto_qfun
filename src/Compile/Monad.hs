module Compile.Monad (
  DeclMap,
  Value (..),
  CompState (..),
  Comp,
  emptyState,
  runComp,
  throwC,
  unsupported,
  valueKind,
  emitGate,
  flushPending,
  emitStep,
  bindName,
  widthOfRegister,
  expectWires,
  expectBits,
  expectNat,
  buildDeclMap,
) where

import Control.Monad (unless, when)
import Control.Monad.State (StateT, evalStateT, gets, modify, lift)
import qualified Data.Map as Map
import Compile.Error (CompileError (..), ValueKind (..))
import HQP.QOp.Syntax (QOp, Step (..), (>:))
import qualified TypedAST as T

type DeclMap = Map.Map T.Identifier T.Decl

buildDeclMap :: T.Program -> DeclMap
buildDeclMap prog =
  Map.fromList [(T.declIdentifier d, d) | d <- T.programDecls prog]

data Value
  = VWires [Int]
  | VBits [Int] -- classical bits still identified with measured qubit wires
  | VNat Int
  | VTuple [Value]
  deriving (Eq, Show)

-- TODO: Maybe add the decleration map to the state?
data CompState = CompState
  { csEnv :: Map.Map T.Identifier Value -- local bindings
  , csWidth :: Maybe Int -- Size of quantum register
  , csPending :: [QOp] -- left-to-right gate order not yet in an HQP Step
  , csSteps :: [Step] -- newest at head, will be reversed at the end
  }

emptyState :: CompState
emptyState = CompState Map.empty Nothing [] []

-- | Same shape as @TC@: state over @Either@ errors.
type Comp a = StateT CompState (Either CompileError) a

runComp :: Comp a -> Either CompileError a
runComp m = evalStateT m emptyState

throwC :: CompileError -> Comp a
throwC = lift . Left

unsupported :: String -> Comp a
unsupported = throwC . UnsupportedError

-- | Adds a single qubit gate as a pending gate.
emitGate :: QOp -> Comp ()
emitGate g = modify $ \s -> s {csPending = csPending s ++ [g]}

-- | Flush any pending gates as a single Unitary step.
flushPending :: Comp ()
flushPending = do
  pending <- gets csPending
  unless (null pending) $ do 
    let u = foldl1 (>:) pending -- safe due to unless
    emitStep (Unitary u)
    modify $ \s -> s {csPending = []}

emitStep :: Step -> Comp ()
emitStep step = modify $ \s -> s {csSteps = step : csSteps s}

-- | Bind a name to a value in the environment.
bindName :: T.Identifier -> Value -> Comp ()
bindName name v = do
  exists <- gets (Map.member name . csEnv)
  when exists $
    throwC (RebindingVariableError name)
  modify $ \s -> s {csEnv = Map.insert name v (csEnv s)}


-- | Returns the width of the current program register
widthOfRegister :: Comp Int
widthOfRegister =
  gets csWidth >>= \case
    Just n -> pure n
    Nothing -> throwC (InvalidOpError "gate used before qinit")

-- | Expect a value to be a list of qubit wires. String is context for error messages.
expectWires :: String -> Value -> Comp [Int]
expectWires _ (VWires ws) = pure ws
expectWires ctx other =
  throwC (ValueKindMismatchError ctx KindWires (valueKind other))

expectBits :: String -> Value -> Comp [Int]
expectBits _ (VBits bs) = pure bs
expectBits ctx other =
  throwC (ValueKindMismatchError ctx KindBits (valueKind other))

expectNat :: String -> Value -> Comp Int
expectNat _ (VNat n) = pure n
expectNat ctx other =
  throwC (ValueKindMismatchError ctx KindNat (valueKind other))

valueKind :: Value -> ValueKind
valueKind = \case
  VWires _ -> KindWires
  VBits _ -> KindBits
  VNat _ -> KindNat
  VTuple _ -> KindTuple
