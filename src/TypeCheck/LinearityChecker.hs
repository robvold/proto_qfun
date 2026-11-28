module TypeCheck.LinearityChecker (
  checkLinearity,
) where

import qualified TypedAST as T
import AST (FunctionTypeExpression (..))
import TypeCheck.Error (TypeError (..))
import TypeCheck.Helpers (builtins)  
import TypeCheck.Monad (TCState (..), TC, throwTC)
import qualified Data.Map as Map
import Control.Monad (when, unless)
import Control.Monad.State (gets, modify)
import Data.List (sort, (\\))

-- | Check linearity of a program.
checkLinearity :: T.Program -> TC ()
checkLinearity (T.Program decls) =
  mapM_ checkDeclLin decls

checkDeclLin :: T.Decl -> TC ()
checkDeclLin decl = do
  let name = T.declIdentifier decl
  let isRev = isReversible (T.declType decl)
  modify $ \s -> s {inReversibleContext = isRev}
  checkReversibleCardinality (T.declType decl) -- Only checks for reversible functions.
  mapM_ (checkClauseLin name) (T.declClauses decl) -- Checks linear use of variables in all types of functions
  where
    isReversible (T.TReversibleFunction _ _) = True
    isReversible _ = False


checkClauseLin :: T.Identifier -> T.FunClause -> TC ()
checkClauseLin name clause = do
  resetLiveState
  modify $ \s -> s {usedNonReversible = False}
  bindPattern (T.clauseParams clause)
  checkExpr (T.clauseRhs clause)
  assertNoUnused -- Checks that all live variables are used.
    -- Checks that at least one non-reversible function is used in a non-reversible context.
  isRev <- gets inReversibleContext
  usedNonReversible <- gets usedNonReversible
  when (not isRev && not usedNonReversible) $
      throwTC (ShouldBeReversibleError name)
  
  

resetLiveState :: TC ()
resetLiveState =
  modify (\s -> s { liveVar = [], killedVar = [], bitCount = 0 })

addLive :: T.Identifier -> TC ()
addLive name = do
  lives <- gets liveVar
  when (name `elem` lives) $
    throwTC (VariableAlreadyLiveError name)
  modify $ \s ->
    s
      { liveVar = name : liveVar s
      , killedVar = filter (/= name) (killedVar s) -- Allows for rebinding: ex q = H q. 
      }

useVar :: T.Identifier -> TC ()
useVar name = do
  lives <- gets liveVar
  killed <- gets killedVar
  if name `elem` killed
    then throwTC (MultipleVariableUseError name)
    else
      if name `elem` lives
        then
          modify $ \s ->
            s
              { liveVar = filter (/= name) (liveVar s)
              , killedVar = name : killedVar s
              }
        else
          throwTC (VariableNotLiveError name)

assertNoUnused :: TC ()
assertNoUnused = do
  lives <- gets liveVar
  bitCount <- gets bitCount
  when (bitCount /= 0) $
    throwTC (UnusedLinearBitsError bitCount)
  unless (null lives) $
    throwTC (UnusedLinearVariablesError lives)

-- True if name is a known non-reversible function (user decl or builtin).
isNonReversibleFunction :: T.Identifier -> TC Bool
isNonReversibleFunction "qinit" = pure True
isNonReversibleFunction name = do
  decls <- gets declerations
  case Map.lookup name decls `orElse` fmap fst (Map.lookup name builtins) of
    Just (TReversibleFunction _ _) -> pure False
    Just _ -> pure True
    Nothing -> throwTC (UnknownFunctionError name)
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- In a <-> body, reject non-reversible calls.
-- In a -> body, record that a non-reversible calls was used (for should-be-<-> check).
checkCall :: T.Identifier -> TC ()
checkCall name = do
  nonRev <- isNonReversibleFunction name
  rev <- gets inReversibleContext
  if rev
    then when nonRev $ throwTC (ReversibleCallError name)
    else when nonRev $ modify (\s -> s { usedNonReversible = True })

--------------------------------------------------------------------------------
-- Bind patterns (names only)
--------------------------------------------------------------------------------

bindPattern :: T.Pattern -> TC ()
bindPattern T.PNoArg = pure ()
bindPattern (T.PLeftExpr le) = bindLeft le

bindLeft :: T.LeftExpr -> TC ()
bindLeft (T.PVar name) = addLive name
bindLeft (T.PCons h t) = bindLeft h >> bindLeft t
bindLeft T.PNil = pure ()
bindLeft (T.PTuple es) = mapM_ bindLeft es
bindLeft (T.PDataType (T.LitBit _)) = modify (\s -> s { bitCount = bitCount s + 1 })
bindLeft (T.PAppFunction name _) =
  throwTC (FunctionApplicationInPatternError name)
bindLeft (T.PBuiltin b _) =
  throwTC (FunctionApplicationInPatternError (show b))
bindLeft (T.PAppFunctionNoArg name) =
  throwTC (FunctionApplicationInPatternError name)
bindLeft (T.PQinit _) =
  throwTC (FunctionApplicationInPatternError "qinit")
bindLeft (T.PUncall _ _) =
  throwTC (FunctionApplicationInPatternError "uncall")
bindLeft (T.PCtrl _ _) =
  throwTC (FunctionApplicationInPatternError "ctrl")
bindLeft (T.PLift _ _) =
  throwTC (FunctionApplicationInPatternError "lift")


--------------------------------------------------------------------------------
-- Walk expressions / left-expressions (consume on PVar)
--------------------------------------------------------------------------------

checkExpr :: T.Expr -> TC ()
checkExpr (T.ELeftExpr le) =
  checkLeft le
checkExpr (T.ELetExpr (pat, rhs) body) = do
  checkExpr rhs
  bindPattern pat
  checkExpr body
checkExpr (T.ECase scrut arms) = do
  checkExpr scrut
  liveAfter   <- gets liveVar
  killedAfter <- gets killedVar
  bitsAfter   <- gets bitCount
  results <- mapM (checkCaseArm liveAfter killedAfter bitsAfter) arms
  case results of
    [] -> pure ()  -- EmptyCaseError is raised earlier, in Checker
    (lives0, bits0) : rest -> do
      when (any ((/= lives0) . fst) rest) $
        throwTC (LinearityError "case arms consume different variables")
      when (any ((/= bits0) . snd) rest) $
        throwTC (LinearityError "case arms write back different numbers of bit literals")
      modify $ \s -> s
        { liveVar   = lives0
        , killedVar = (liveAfter \\ lives0) ++ killedAfter
        , bitCount  = bits0
        }
  

checkCaseArm :: [T.Identifier] -> [T.Identifier] -> Int -> (T.LeftExpr, T.Expr) -> TC ([T.Identifier], Int)
checkCaseArm liveBefore killedBefore bitsBefore (pat, body) = do
  modify $ \s -> s { liveVar = liveBefore, killedVar = killedBefore, bitCount = bitsBefore }
  bindLeft pat
  checkExpr body
  lives <- gets liveVar
  bits  <- gets bitCount
  let leftover = filter (`notElem` liveBefore) lives
  unless (null leftover) $ throwTC (UnusedLinearVariablesError leftover)
  when (bits > bitsBefore) $ throwTC (UnusedLinearBitsError (bits - bitsBefore))
  pure (sort lives, bits)

checkLeft :: T.LeftExpr -> TC ()
checkLeft (T.PVar name) = useVar name
checkLeft (T.PCons h t) = checkLeft h >> checkLeft t
checkLeft T.PNil = pure ()
checkLeft (T.PTuple es) = mapM_ checkLeft es
checkLeft (T.PDataType (T.LitBit _)) = do
  n <- gets bitCount
  when (n < 1) $ throwTC (UnusedLinearBitsError n)
  modify (\s -> s { bitCount = n - 1 })
checkLeft (T.PAppFunction name arg) = do
  checkCall name
  checkLeft arg
checkLeft (T.PBuiltin b arg) = do
  checkCall (show b)
  checkLeft arg
checkLeft (T.PAppFunctionNoArg name) =
  checkCall name
checkLeft (T.PQinit _) =
  checkCall "qinit"
checkLeft (T.PUncall name arg) = checkCall name >> checkLeft arg
checkLeft (T.PCtrl name arg) = checkCall name >> checkLeft arg
checkLeft (T.PLift name arg) = checkCall name >> checkLeft arg

--------------------------------------------------------------------------------
-- Cardinality (for <-> functions)
--------------------------------------------------------------------------------

-- One classical factor and one quantum factor.
data SpaceSize = Factors ClassicalFactor QuantumFactor
  deriving (Show, Eq)

data ClassicalFactor
  = NoClassical
  | Discrete Integer
  deriving (Show, Eq)

data QuantumFactor
  = NoQuantum
  | HilbertSpace Integer
  deriving (Show, Eq)

-- <-> signatures: input and output must span the same space size.
checkReversibleCardinality :: T.FunctionTypeExpression -> TC ()
checkReversibleCardinality (T.TReversibleFunction inp out) =
  unless (cardinality inp == cardinality out) $
    throwTC (ReversibleCardinalityError (show inp) (show out))
checkReversibleCardinality _ = pure ()

cardinality :: T.TypeExpr -> SpaceSize
cardinality (T.TPrim T.TBit) = Factors (Discrete 2) NoQuantum
cardinality (T.TPrim T.TQubit) = Factors NoClassical (HilbertSpace 2)
cardinality (T.TVec t n) = raiseSize n (cardinality t)
cardinality (T.TTuple ts) =
  foldr mulSize (Factors NoClassical NoQuantum) (map cardinality ts)


-- Raise a size to a vector length. n = 0 is one empty vector (size 1).
raiseSize :: Integer -> SpaceSize -> SpaceSize
raiseSize n (Factors c q) = Factors (raiseClassical n c) (raiseQuantum n q)
  where
    raiseClassical :: Integer -> ClassicalFactor -> ClassicalFactor
    raiseClassical _ NoClassical = NoClassical
    raiseClassical m (Discrete k) = Discrete (k ^ m)
    raiseQuantum :: Integer -> QuantumFactor -> QuantumFactor
    raiseQuantum _ NoQuantum = NoQuantum
    raiseQuantum m (HilbertSpace d) = HilbertSpace (d ^ m)

-- Multiply sizes.
mulSize :: SpaceSize -> SpaceSize -> SpaceSize
mulSize (Factors c1 q1) (Factors c2 q2) =
  Factors (mulClassical c1 c2) (mulQuantum q1 q2)
  where
    mulClassical :: ClassicalFactor -> ClassicalFactor -> ClassicalFactor
    mulClassical NoClassical x = x
    mulClassical x NoClassical = x
    mulClassical (Discrete a) (Discrete b) = Discrete (a * b)
    mulQuantum :: QuantumFactor -> QuantumFactor -> QuantumFactor
    mulQuantum NoQuantum x = x
    mulQuantum x NoQuantum = x
    mulQuantum (HilbertSpace a) (HilbertSpace b) = HilbertSpace (a * b)

