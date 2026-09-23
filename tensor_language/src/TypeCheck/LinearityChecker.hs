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

-- Walk TypedAST after check/elab; all binders are linear.
checkLinearity :: T.Program -> TC ()
checkLinearity (T.Program decls) =
  mapM_ checkDeclLin decls

checkDeclLin :: T.Decl -> TC ()
checkDeclLin decl = do
  let rev = isReversible (T.declType decl)
  modify $ \s -> s {inReversibleContext = rev}
  checkReversibleCardinality (T.declType decl) -- Only checks for reversible functions.
  mapM_ checkClauseLin (T.declClauses decl) -- Checks linear use of variables in all types of functions
  -- -> with an argument: body must use some non-reversible op (else it should be <->).
  -- Nullary -> cannot be <-> in the type language, so skip.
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
  assertNoUnused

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

-- In a <-> body, reject non-reversible callees.
-- In a -> body, record that a non-reversible callee was used (for should-be-<-> check).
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
-- Cardinality / same space size (for <-> discipline)
--------------------------------------------------------------------------------

data SpaceSize 
  = Discrete Integer 
  | HilbertSpace Integer 
  | Countable
  | Unknown 
  deriving (Show, Eq)

-- <-> signatures: input and output must span the same space size.
checkReversibleCardinality :: T.FunctionTypeExpression -> TC ()
checkReversibleCardinality (T.TReversibleFunction inp out) =
  unless (sameSpaceSize inp out) $
    throwTC (ReversibleCardinalityError (show inp) (show out))
checkReversibleCardinality _ = pure ()

-- | Finite inhabitant count when known.
-- Bit/Qubit = 2; Nat/Program unknown; TVec t n = |t|^n; tuples = product; poly-vec unknown.
cardinality :: T.TypeExpr -> Maybe Integer
cardinality (T.TPrim T.TBit) = Just 2
cardinality (T.TPrim T.TQubit) = Just 2 -- TODO: What should it be here? 
cardinality (T.TPrim T.TNat) = Nothing -- TODO: Find a solution for this. 
cardinality (T.TPrim T.TProgram) = Nothing
cardinality (T.TVec t n)
  | n < 0 = Nothing
  | otherwise = fmap (^ n) (cardinality t)
cardinality (T.TPolymorphicVec _) = Nothing -- TODO: Find a solution for this. 
cardinality (T.TTuple ts) = product <$> traverse cardinality ts

-- | True when both types span the same finite space, or both are open
-- poly-vectors whose element types have the same (known) cardinality.
sameSpaceSize :: T.TypeExpr -> T.TypeExpr -> Bool
sameSpaceSize a b =
  case (cardinality a, cardinality b) of
    (Just n, Just m) -> n == m
    _ -> sameOpenPolySpace a b

sameOpenPolySpace :: T.TypeExpr -> T.TypeExpr -> Bool -- TODO: Maybe just fail it instead as you don't know the length.
sameOpenPolySpace (T.TPolymorphicVec e1) (T.TPolymorphicVec e2) =
  case (cardinality e1, cardinality e2) of
    (Just c1, Just c2) -> c1 == c2
    _ -> False
sameOpenPolySpace _ _ = False

-- TODO: Tenk på senere
-- Kan man duplisere klassisk data?
   -- Sier nei nå, ser hvordan det påvirker på underligende representasjon, final compile target.
-- Må lengde alltid perserveres? Men da får man problem med rekursive kall?
   -- Eller skal man bare perservere lengden på rev-funcs?
