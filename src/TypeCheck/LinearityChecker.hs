module TypeCheck.LinearityChecker (
  checkLinearity,
) where

import qualified TypedAST as T
import AST (FunctionTypeExpression (..))
import TypeCheck.Error (TypeError (..), FunctionArity (..))
import TypeCheck.Helpers (builtins)
import TypeCheck.Monad (TCState (..), TC, throwTC)
import qualified Data.Map as Map
import Data.List (nub)
import Types (Bit (..))
import Control.Monad (when, unless)
import Control.Monad.State (gets, modify)

-- | Check linearity of a program.
checkLinearity :: T.Program -> TC ()
checkLinearity (T.Program decls) =
  mapM_ checkDeclLin decls

checkDeclLin :: T.Decl -> TC ()
checkDeclLin decl = do
  let rev = isReversible (T.declType decl)
  modify $ \s -> s {inReversibleContext = rev}
  checkReversibleCardinality (T.declType decl) -- Only checks for reversible functions.
  mapM_ checkClauseLin (T.declClauses decl) -- Checks linear use of variables in all types of functions
  checkDeclExhaustive decl
  
  -- Checks that at least one non-reversible function is used in a non-reversible context.
  unless rev $
    case T.declType decl of
      T.TNonReversibleFunctionNoArg _ ->
        pure ()
      _ -> do
        used <- gets usedNonReversible
        unless used $
          throwTC (ShouldBeReversibleError (T.declIdentifier decl))
  where
    isReversible (T.TReversibleFunction _ _) = True
    isReversible _ = False


checkClauseLin :: T.FunClause -> TC ()
checkClauseLin clause = do
  resetLiveState
  bindPattern (T.clauseParams clause)
  checkExpr (T.clauseRhs clause)
  assertNoUnused -- Checks that all live variables are used.

resetLiveState :: TC ()
resetLiveState =
  modify (\s -> s { liveVar = [], killedVar = [] })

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
  unless (null lives) $
    throwTC (UnusedLinearVariablesError lives)

-- True if name is a known non-reversible function (user decl or builtin).
isNonReversibleFunction :: T.Identifier -> TC Bool
isNonReversibleFunction name = do
  decls <- gets declerations
  pure $ case Map.lookup name decls `orElse` Map.lookup name builtins of
    Just (TReversibleFunction _ _) -> False
    Just _ -> True
    Nothing -> False
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- In a <-> body, reject non-reversible calls.
-- In a -> body, record that a non-reversible calls was used (for should-be-<-> check).
checkCall :: T.Identifier -> TC ()
checkCall name = do
  rev <- gets inReversibleContext
  nonRev <- isNonReversibleFunction name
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
bindLeft (T.PDataType _) = pure ()
bindLeft (T.PAppFunction name _) =
  throwTC (FunctionApplicationInPatternError name)
bindLeft (T.PAppFunctionNoArg name) =
  throwTC (FunctionApplicationInPatternError name)


--------------------------------------------------------------------------------
-- Walk expressions / left-expressions (consume on PVar)
--------------------------------------------------------------------------------

checkExpr :: T.Expr -> TC ()
checkExpr (T.ELeftExpr le) =
  checkLeft le
checkExpr (T.ELetExpr bindings body) = do
  mapM_ checkLetBinding bindings
  checkExpr body
checkExpr (T.ECase scrut arms) = do -- TODO: Extra check this code.
  checkExpr scrut
  liveAfter <- gets liveVar
  killedAfter <- gets killedVar
  mapM_ (checkCaseArm liveAfter killedAfter) arms
  -- Each arm consumed every var that was live after the scrutinee.
  modify $ \s ->
    s
      { liveVar = []
      , killedVar = liveAfter ++ killedAfter
      }

checkLetBinding :: (T.Pattern, T.Expr) -> TC ()
checkLetBinding (pat, rhs) = do
  checkExpr rhs
  bindPattern pat

checkCaseArm :: [T.Identifier] -> [T.Identifier] -> (T.LeftExpr, T.Expr) -> TC ()
checkCaseArm liveAfter killedAfter (pat, body) = do
  modify $ \s -> s { liveVar = liveAfter, killedVar = killedAfter }
  bindLeft pat
  checkExpr body
  assertNoUnused

checkLeft :: T.LeftExpr -> TC ()
checkLeft (T.PVar name) = useVar name
checkLeft (T.PCons h t) = checkLeft h >> checkLeft t
checkLeft T.PNil = pure ()
checkLeft (T.PTuple es) = mapM_ checkLeft es
checkLeft (T.PDataType _) = pure ()
checkLeft (T.PAppFunction name arg) = do
  checkCall name
  checkLeft arg
checkLeft (T.PAppFunctionNoArg name) =
  checkCall name

--------------------------------------------------------------------------------
-- Cardinality (for <-> functions)
--------------------------------------------------------------------------------

-- TODO: Simplify this part when potentially removing peano numbers.

-- One classical factor and one quantum factor.
data SpaceSize = Factors ClassicalFactor QuantumFactor
  deriving (Show, Eq)

data ClassicalFactor
  = NoClassical
  | Discrete Integer
  | Countable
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
cardinality (T.TPrim T.TNat) = Factors Countable NoQuantum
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
    raiseClassical 0 Countable = Discrete 1
    raiseClassical _ Countable = Countable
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
    mulClassical Countable (Discrete _) = Countable
    mulClassical (Discrete _) Countable = Countable
    mulClassical Countable Countable = Countable
    mulQuantum :: QuantumFactor -> QuantumFactor -> QuantumFactor
    mulQuantum NoQuantum x = x
    mulQuantum x NoQuantum = x
    mulQuantum (HilbertSpace a) (HilbertSpace b) = HilbertSpace (a * b)

-- TODO: Tenk på senere
-- Kan man duplisere klassisk data?
   -- Sier nei nå, ser hvordan det påvirker på underligende representasjon, final compile target.
-- Må lengde alltid perserveres? Men da får man problem med rekursive kall?
   -- Eller skal man bare perservere lengden på rev-funcs?


--------------------------------------------------------------------------------
-- Exhaustive and orthogonality checking
--------------------------------------------------------------------------------

-- TODO: Look into this
-- Question: Should this be allowed?
-- Looks more like RFun, with a first match policy.
-- f :: Bit[2] <-> Bit[2]
-- f [0,0] = [0,1]
-- f [0,1] = [0,0]
-- f b = b
-- This could compile down to "DirectSum X Id", so it could be considerd a valid function.
-- I will not allow this for now, but we could allow it in the future!
-- Write about this in the report, and argue that I don't want any hidden behavior.

-- Should this also typecheck? 
-- It only flips the first bit and keeps the rest of the array unchanged.
-- f :: Bit[2] <-> Bit[2]
-- f 0: qs = 1 : qs
-- f 1: qs = 0 : qs

-- This should typecheck
-- f :: Bit[4] <-> Bit[4]
-- f 0 : b1 : bs = 0 : b1 : bs
-- f 1 : b1 : bs = 1 : (not b1) : bs


-- potetial annen algo:
-- Check pattern element vis, leg dette i en ny liste og sjekk at alle elementene er unike.


-- TODO: Rename function to a more descriptive name
checkDeclExhaustive :: T.Decl -> TC ()
checkDeclExhaustive decl =
  checkPatternExhaustive inType patternList
  where
    patternList = map T.clauseParams (T.declClauses decl)
    inType = inputType (T.declType decl)

-- Input type of a -> or <-> declaration. Nullary decls have none.
inputType :: T.FunctionTypeExpression -> Maybe T.TypeExpr
inputType (T.TReversibleFunction t _) = Just t
inputType (T.TNonReversibleFunction t _) = Just t
inputType (T.TNonReversibleFunctionNoArg _) = Nothing

-- Total classical bits. Qubits and other fields contribute nothing.
bitWidth :: T.TypeExpr -> Maybe Integer
bitWidth t = if bitCount t == 0 then Nothing else Just (bitCount t)

bitCount :: T.TypeExpr -> Integer
bitCount (T.TPrim T.TBit) = 1
bitCount (T.TVec (T.TPrim T.TBit) n) = n
bitCount (T.TTuple ts) = sum (map bitCount ts)
bitCount _ = 0

-- This function checks pattern exhaustiveness and orthogonality
checkPatternExhaustive :: Maybe T.TypeExpr -> [T.Pattern] -> TC ()
checkPatternExhaustive mInput pats =
  case mInput of
    Just ty
      | Just bitWidthNumber <- bitWidth ty ->
          case traverse (bitArm ty) pats of
            Just arms -> checkBitArms bitWidthNumber arms
            Nothing -> rejectSame pats
    _ ->
      throwTC (FunctionArityError "checkPatternExhaustive" NoArguments OneArgument)
  where
    -- Fallback when the arms are not bit patterns.
    rejectSame patternList =
      when (length (nub patternList) < length patternList) $
        throwTC OverlappingArms

-- 0:qs on Bit[2] covers [0,0] and [0,1].
-- armSpan already rejects a mask whose length is not the bit width.
checkBitArms :: Integer -> [BitPrefix] -> TC ()
checkBitArms bitWidthNum arms = do
  mapM_ (armSpan bitWidthNum) arms
  let covered = concatMap expand arms
      unique = nub covered
  when (length unique < length covered) $
    throwTC OverlappingArms
  when (bitWidthNum < 0 || fromIntegral (length unique) /= (2 ^ bitWidthNum :: Integer)) $
    throwTC InexhaustiveArms

-- The mask must be exactly the declared bit width.
armSpan :: Integer -> BitPrefix -> TC ()
armSpan bitWidthNum (BitPrefix slots)
  | fromIntegral (length slots) == bitWidthNum = pure ()
  | otherwise = throwTC (NotCorrectArmLengthError bitWidthNum (fromIntegral (length slots)))

-- Lists every completion of the wildcard holes. Fine while the bit width stays small.
expand :: BitPrefix -> [[Bool]]
expand (BitPrefix slots) =
  sequence (map choice slots)
  where
    choice Nothing = [False, True]
    choice (Just b) = [b]

-- Just b is a fixed bit. Nothing is a wildcard at that position.
data BitPrefix = BitPrefix [Maybe Bool]

bitArm :: T.TypeExpr -> T.Pattern -> Maybe BitPrefix
bitArm ty (T.PLeftExpr le) = bitSlots ty le
bitArm _ T.PNoArg = Nothing

-- Collect only the bit positions, left to right. A qubit field is skipped.
bitSlots :: T.TypeExpr -> T.LeftExpr -> Maybe BitPrefix
bitSlots ty (T.PVar _) =
  Just (BitPrefix (replicate (fromIntegral (bitCount ty)) Nothing))
bitSlots (T.TPrim T.TBit) (T.PDataType (T.LitBit (Bit b))) =
  Just (BitPrefix [Just b])
bitSlots (T.TVec (T.TPrim T.TBit) n) le =
  vecSlots n le
bitSlots (T.TTuple ts) (T.PTuple es)
  | length ts == length es =
      BitPrefix . concat <$> traverse (uncurry component) (zip ts es)
bitSlots ty _
  | bitCount ty == 0 = Just (BitPrefix [])
bitSlots _ _ = Nothing

component :: T.TypeExpr -> T.LeftExpr -> Maybe [Maybe Bool]
component ty le
  | bitCount ty == 0 = Just []
  | otherwise = do
      BitPrefix xs <- bitSlots ty le
      pure xs

-- A bit vector is a concrete prefix, then optionally one variable tail.
vecSlots :: Integer -> T.LeftExpr -> Maybe BitPrefix
vecSlots n le = do
  (prefix, wild) <- vecSpine le
  let fixed = map Just prefix
      missing = fromIntegral n - length prefix
  pure $
    if wild
      then BitPrefix (fixed ++ replicate missing Nothing)
      else BitPrefix fixed

vecSpine :: T.LeftExpr -> Maybe ([Bool], Bool)
vecSpine (T.PDataType (T.LitBit (Bit b))) = Just ([b], False)
vecSpine T.PNil = Just ([], False)
vecSpine (T.PVar _) = Just ([], True)
vecSpine (T.PCons a b) = do
  (as, aw) <- vecSpine a
  (bs, bw) <- vecSpine b
  -- A variable covers the tail, so it cannot be followed by more bits.
  if aw then Nothing else Just (as ++ bs, bw)
vecSpine _ = Nothing

