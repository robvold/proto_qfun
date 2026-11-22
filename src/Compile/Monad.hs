module Compile.Monad (
  DeclMap,
  Value (..),
  CompState (..),
  Comp,
  emptyState,
  runComp,
  throwC,
  notSupportedYet,
  emitGate,
  flushPending,
  emitStep,
  bindName,
  widthOfRegister,
  buildDeclMap,
) where

import Control.Monad (unless, when)
import Control.Monad.State (StateT, evalStateT, gets, modify, lift)
import qualified Data.Map as Map
import Compile.Error (CompileError (..))
import HQP.QOp.Syntax (QOp, Step (..), (>:))
import qualified TypedAST as T
import Types (Bit)


type DeclMap = Map.Map T.Identifier T.Decl

buildDeclMap :: T.Program -> DeclMap
buildDeclMap prog =
  Map.fromList [(T.declIdentifier d, d) | d <- T.programDecls prog]

data Value
  = VWires [Int] -- wire numbers, in argument order
  deriving (Eq, Show)

-- TODO: Maybe add the decleration map to the state?
data CompState = CompState
  { csEnv :: Map.Map T.Identifier Value -- local bindings, name to wire(s)
  , csWidth :: Maybe Int -- Size of quantum register
  , csPending :: [QOp] -- left-to-right gate order not yet in an HQP Step
  , csSteps :: [Step] -- newest at head, will be reversed at the end
  , csLit :: Maybe (Int, Bit) -- scrutinee wire and pattern bit, set while an arm compiles
  , csFlip :: Bool -- a body literal differed from the pattern bit
  }

emptyState :: CompState
emptyState = CompState Map.empty Nothing [] [] Nothing False

-- | Same shape as @TC@: state over @Either@ errors.
type Comp a = StateT CompState (Either CompileError) a

runComp :: Comp a -> Either CompileError a
runComp m = evalStateT m emptyState

throwC :: CompileError -> Comp a
throwC = lift . Left

notSupportedYet :: String -> Comp a
notSupportedYet = throwC . NotSupportedYetError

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
