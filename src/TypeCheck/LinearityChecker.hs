module TypeCheck.LinearityChecker (
  checkLinearity,
) where

import qualified TypedAST as T
import AST (FunctionTypeExpression (..))
import TypeCheck.Error (TypeError (..))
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

-- Should this also typecheck? 
-- It only flips the first bit and keeps the rest of the array unchanged.
-- f :: Bit[2] <-> Bit[2]
-- f 0: qs = 1 : qs
-- f 1: qs = 0 : qs



-- TODO: Rename function to a more descriptive name
checkDeclExhaustive :: T.Decl -> TC ()
checkDeclExhaustive decl =
  checkPatternExhaustive (map T.clauseParams (T.declClauses decl))

-- This function checks pattern exhaustiveness and orthogonality
checkPatternExhaustive :: [T.Pattern] -> TC ()
checkPatternExhaustive pats =
  -- potetial annen algo:
  -- Check pattern element vis, leg dette i en ny liste og sjekk at alle elementene er unike.
  case traverse bitPattern pats of
    Just lst -> do
      let lens = map length lst
          l0 = head lens
      when (any (/= l0) lens) $
        throwTC (NonEqualArmLengths lens)
      rejectSame lst
    Nothing ->
      rejectSame pats
  where
    -- Same value twice means the arms are not orthogonal.
    rejectSame xs = -- xs is a list of patterns in list format
      when (length (nub xs) < length xs) $
        throwTC OverlappingArms
 

  -- case traverse bitPattern pats of
  --   Just (p0 : rest) ->
  --       let paths = p0 : rest
  --           k = length p0
  --           unique = nub paths
  --        in if any ((/= k) . length) paths
  --             then throwTC InexhaustiveArms
  --             else do
  --               when (length unique < length paths) $
  --                 throwTC OverlappingArms
  --               unless (length unique == 2 ^ k) $
  --                 throwTC InexhaustiveArms
  --   _ ->
  --     when (or [overlaps a b | (a, bs) <- picks pats, b <- bs]) $
  --       throwTC OverlappingArms
  -- where
  --   picks [] = []
  --   picks (y : ys) = (y, ys) : picks ys

bitPattern :: T.Pattern -> Maybe [Bool]
bitPattern (T.PLeftExpr le) = bitPath le
bitPattern T.PNoArg = Nothing

bitPath :: T.LeftExpr -> Maybe [Bool]
bitPath (T.PDataType (T.LitBit (Bit b))) = Just [b]
bitPath T.PNil = Just []
bitPath (T.PCons a b) = (++) <$> bitPath a <*> bitPath b
bitPath _ = Nothing

-- These might not have the bahavior I want
-- overlaps :: T.Pattern -> T.Pattern -> Bool
-- overlaps T.PNoArg T.PNoArg = True
-- overlaps (T.PLeftExpr a) (T.PLeftExpr b) = overlapsLeft a b
-- overlaps _ _ = False

-- overlapsLeft :: T.LeftExpr -> T.LeftExpr -> Bool
-- overlapsLeft (T.PVar _) _ = True
-- overlapsLeft _ (T.PVar _) = True
-- overlapsLeft (T.PDataType d1) (T.PDataType d2) = d1 == d2
-- overlapsLeft (T.PCons a b) (T.PCons c d) = overlapsLeft a c && overlapsLeft b d
-- overlapsLeft T.PNil T.PNil = True
-- overlapsLeft (T.PTuple xs) (T.PTuple ys) =
--   length xs == length ys && and (zipWith overlapsLeft xs ys)
-- overlapsLeft _ _ = False
