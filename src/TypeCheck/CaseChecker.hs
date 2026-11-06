module TypeCheck.CaseChecker (
  checkDeclCoverage,
  checkPatternCoverage,
) where

import TypedAST
import TypeCheck.Error (TypeError (..))
import TypeCheck.Monad (TC, TCState (..), throwTC)
import Types (Bit (..))
import qualified Data.Map as M
import Data.Maybe (isJust)
import Control.Monad (when, foldM, zipWithM, unless)
import Control.Monad.State (gets)

--------------------------------------------------------------------------------
-- Exported functions
--------------------------------------------------------------------------------

checkDeclCoverage :: Decl -> TC Decl
checkDeclCoverage decl = do
  let clauses = declClauses decl
      patternList = map clauseParams clauses
      inType = inputType (declType decl)
  checkPatternCoverage inType patternList
  let merged = [clausesToCase clauses]
      rhsList = map clauseRhs merged
  rhss' <- checkResults rhsList
  pure decl { declClauses = zipWith setRhs merged rhss' }
  where
    setRhs clause rhs = clause { clauseRhs = rhs }


checkPatternCoverage :: Maybe TypeExpr -> [Pattern] -> TC ()
checkPatternCoverage mInput pats =
  checkPatterns mInput pats

--------------------------------------------------------------------------------
-- Helper functions
--------------------------------------------------------------------------------

-- One argument clause per function. The patterns become the arms of a case on the argument.
clausesToCase :: [FunClause] -> FunClause
clausesToCase clauses
  | length clauses > 1 = 
    case traverse clauseArm clauses of
      Just arms -> FunClause (PLeftExpr (PVar argName)) (ECase (ELeftExpr (PVar argName)) arms)
      Nothing -> clauses !! 0
  | otherwise = clauses !! 0
  where
    argName = "#" -- not a source identifier, so it cannot clash with a name in an arm
    clauseArm (FunClause (PLeftExpr pat) rhs) = Just (pat, rhs)
    clauseArm _ = Nothing

--------------------------------------------------------------------------------
-- Exhaustive and orthogonality checking of patterns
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

-- f :: Bit[4] <-> Bit[4]
-- f 0 : bs = 1 : bs
-- f 1 : bs = 0 : bs


-- Total classical bits. Qubits and other fields contribute 0.
bitWidth :: TypeExpr -> Integer
bitWidth (TPrim TBit) = 1
bitWidth (TVec (TPrim TBit) n) = n
bitWidth (TTuple ts) = sum (map bitWidth ts)
bitWidth _ = 0

checkPatterns :: Maybe TypeExpr -> [Pattern] -> TC ()
checkPatterns mInput pats =
  case mInput of
    Just ty ->
      let mArms = traverse (bitArm ty) pats
       in case mArms of
            Just arms -> checkBitArms (bitWidth ty) arms
            Nothing -> throwTC (InvalidPatternError "pattern is not a bit pattern")
    Nothing ->
      pure ()

checkBitArms :: Integer -> [BitPrefix] -> TC ()
checkBitArms bitWidthNum arms = do
  mapM_ (armSpan bitWidthNum) arms
  when (or [masksOverlap a b | (a, bs) <- picks arms, b <- bs]) $
    throwTC OverlappingArms
  when (bitWidthNum < 0 || sum (map coverage arms) /= (2 ^ bitWidthNum :: Integer)) $
    throwTC InexhaustiveArms
  where
    picks [] = []
    picks (y : ys) = (y, ys) : picks ys

-- The mask must be exactly the declared bit width.
armSpan :: Integer -> BitPrefix -> TC ()
armSpan bitWidthNum (BitPrefix slots)
  | fromIntegral (length slots) == bitWidthNum = pure ()
  | otherwise = throwTC (NotCorrectArmLengthError bitWidthNum (fromIntegral (length slots)))

masksOverlap :: BitPrefix -> BitPrefix -> Bool
masksOverlap (BitPrefix as) (BitPrefix bs) =
  and (zipWith agree as bs)
  where
    agree (Literal x) (Literal y) = x == y
    agree _ _ = True

-- Coverage is the number of concrete vectors one arm matches
coverage :: BitPrefix -> Integer
coverage (BitPrefix slots) =
  (2 :: Integer) ^ length (filter hole slots)
  where
    hole Wildcard = True
    hole (Literal _) = False

data PatternElement = Literal Bool | Wildcard
data BitPrefix = BitPrefix [PatternElement]

bitArm :: TypeExpr -> Pattern -> Maybe BitPrefix
bitArm ty (PLeftExpr le) = bitSlots ty le
bitArm _ PNoArg = Nothing

-- Returns the slots from the pattern and the type of the expression.
bitSlots :: TypeExpr -> LeftExpr -> Maybe BitPrefix
bitSlots ty (PVar _) =
  Just (BitPrefix (replicate (fromIntegral (bitWidth ty)) Wildcard))
bitSlots (TPrim TBit) (PDataType (LitBit (Bit b))) =
  Just (BitPrefix [Literal b])
bitSlots (TVec (TPrim TBit) n) le =
  vecSlots n le
bitSlots (TTuple ts) (PTuple es) -- TODO: Check that non-correct arity of tuple is caught before or after this.
  | length ts == length es =
      BitPrefix . concat <$> traverse (uncurry component) (zip ts es)
bitSlots ty _
  | bitWidth ty == 0 = Just (BitPrefix [])
bitSlots _ _ = Nothing

component :: TypeExpr -> LeftExpr -> Maybe [PatternElement]
component ty le
  | bitWidth ty == 0 = Just []
  | otherwise = do
      BitPrefix xs <- bitSlots ty le
      pure xs

-- Returns the slots given a list and its length.
vecSlots :: Integer -> LeftExpr -> Maybe BitPrefix
vecSlots _ PNil =
  Just (BitPrefix [])
vecSlots n (PVar _) =
  Just (BitPrefix (replicate (fromIntegral n) Wildcard))
vecSlots _ (PDataType (LitBit (Bit b))) =
  Just (BitPrefix [Literal b])
vecSlots n (PCons a b)
  | n > 0 = do
      h <- oneBit a
      BitPrefix rest <- vecSlots (n - 1) b
      Just (BitPrefix (h : rest))
      where
        oneBit (PDataType (LitBit (Bit bit))) = Just (Literal bit)
        oneBit (PVar _) = Just Wildcard
        oneBit _ = Nothing
vecSlots _ _ = Nothing


--------------------------------------------------------------------------------
-- Exhaustive and orthogonality checking of RHS/expression coverage
--------------------------------------------------------------------------------

-- Reduce the clause body, reject overlapping leaves, and return that body.
checkResults :: [Expr] -> TC [Expr]
checkResults rhss = do
  reduced <- traverse (reduceExpr []) rhss
  mapM_ orthogonal reduced
  pure reduced

split :: Expr -> TC [Expr]
split (ECase scrut arms) = do
  orthogonal scrut
  unless (allRhsAreBits arms) $ checkScrutunee arms
  concat <$> traverse (split . snd) arms
split (ELetExpr binds body) = do
  mapM_ (orthogonal . snd) binds
  split body
split other = pure [other]

orthogonal :: Expr -> TC ()
orthogonal expr = do
  leaves <- split expr
  when (anyOverlap leaves) $
    throwTC OverlappingArms
  where
    anyOverlap [] = False
    anyOverlap (e : es) = any (\e' -> isJust (unifyExpr M.empty e (e'))) es || anyOverlap es


allRhsAreBits :: [(LeftExpr, Expr)] -> Bool
allRhsAreBits = all (rhsIsBit . snd)
  where
    rhsIsBit (ELeftExpr le) = rhsLeftExprIsBit le
    rhsIsBit _ = False
    rhsLeftExprIsBit le = case le of
      PDataType (LitBit _) -> True
      PNil -> True
      PTuple es -> all rhsLeftExprIsBit es
      PCons a b -> rhsLeftExprIsBit a && rhsLeftExprIsBit b
      _ -> False

checkScrutunee :: [(LeftExpr, Expr)] -> TC ()
checkScrutunee arms = do
  let armSlots = [(slotting pat, slotting leaf) | (pat, ELeftExpr leaf) <- arms]
  when (null armSlots) (pure ())
  let cleanPatterns = [[b | PDataType (LitBit b) <- pat] | (pat, _) <- armSlots]
    -- filter (\(pat) -> pat == PDataType (LitBit _)) (map fst armsSlots)
  pure()
        
  where 
    slotting (PTuple es) = concatMap slotting es
    slotting (PCons a b) = slotting a ++ slotting b
    slotting PNil = []
    slotting basicType = [basicType]


-- -- Fix, might be changed in the future to a better solution
-- apart :: Expr -> Expr
-- apart (ELeftExpr le) =
--   ELeftExpr (foldl (\leftExpr varName -> substLeft varName (PVar (varName ++ "#")) leftExpr) le (leftVars le))
-- apart e = e

-- leftVars :: LeftExpr -> [Identifier]
-- leftVars (PVar var) = [var]
-- leftVars (PCons a b) = leftVars a ++ leftVars b
-- leftVars (PTuple es) = concatMap leftVars es
-- leftVars (PAppFunction _ a) = leftVars a
-- leftVars (PBuiltin _ a) = leftVars a
-- leftVars _ = []

-- Simplify an expression. A case on a known bit continues into that arm.
reduceExpr :: Seen -> Expr -> TC Expr
reduceExpr seen (ELeftExpr le) = ELeftExpr <$> reduceLeft seen le
reduceExpr seen (ELetExpr binds body) = do
  (keptRev, substs) <- foldM (reduceBind seen) ([], []) binds -- kept is bindings that couldn't be substituted away, substs is list of substitutions
  case reverse keptRev of
    [] -> reduceExpr seen (applyBinds substs body)
    kept -> do
      body' <- reduceExpr seen (applyBinds substs body)
      pure (ELetExpr kept body')
reduceExpr seen (ECase scrut arms) = do
  scrut' <- reduceExpr seen scrut
  case scrut' of
    ELeftExpr le
      | Just leaf <- matchingArm le arms ->
          reduceExpr seen leaf
    _ -> ECase scrut' <$> traverse (\(pat, leaf) -> (,) pat <$> reduceExpr seen leaf) arms

reduceLeft :: Seen -> LeftExpr -> TC LeftExpr
reduceLeft seen (PBuiltin b arg) = PBuiltin b <$> reduceLeft seen arg
reduceLeft seen (PAppFunction name arg) = do
  arg' <- reduceLeft seen arg
  clauses <- gets (M.lookup name . definedClauses)
  case matchingClause arg' =<< clauses of
    Just (binds, rhs)
      | (name, arg') `notElem` seen -> do
          reduced <- reduceExpr ((name, arg') : seen) (applyBinds binds rhs)
          case reduced of
            ELeftExpr le -> pure le
            _ -> pure (PAppFunction name arg') -- Application that cannot be reduced further
    _ -> pure (PAppFunction name arg')
reduceLeft seen (PCons a b) = PCons <$> reduceLeft seen a <*> reduceLeft seen b
reduceLeft seen (PTuple es) = PTuple <$> traverse (reduceLeft seen) es
reduceLeft _ other = pure other

reduceBind :: Seen -> ([(Pattern, Expr)], [(Identifier, LeftExpr)]) -> (Pattern, Expr) -> TC ([(Pattern, Expr)], [(Identifier, LeftExpr)])
reduceBind seen (kept, substitutions) (pat, rhs) = do
  rhs' <- reduceExpr seen (applyBinds substitutions rhs)
  case (pat, rhs') of
    (PLeftExpr p, ELeftExpr le)
      | Just bindings <- matchLeft p le ->
          pure (kept, substitutions ++ bindings)
    _ ->
      pure ((pat, rhs') : kept, filter (\(x, _) -> not (patBinds x pat)) substitutions)

type Seen = [(Identifier, LeftExpr)]

matchingClause :: LeftExpr -> [FunClause] -> Maybe ([(Identifier, LeftExpr)], Expr)
matchingClause _ [] = Nothing
matchingClause arg ((FunClause (PLeftExpr pat) rhs) : rest) =
  case matchLeft pat arg of
    Just bindings -> Just (bindings, rhs)
    Nothing    -> matchingClause arg rest
matchingClause arg (_ : rest) = matchingClause arg rest

matchingArm :: LeftExpr -> [(LeftExpr, Expr)] -> Maybe Expr
matchingArm scrutinee arms = do
  bits <- concreteBits scrutinee
  case [leaf | (pat, leaf) <- arms, concreteBits pat == Just bits] of
    [leaf] -> Just leaf
    _ -> Nothing

concreteBits :: LeftExpr -> Maybe [Bool]
concreteBits (PDataType (LitBit (Bit b))) = Just [b]
concreteBits PNil = Just []
concreteBits (PCons a b) = (++) <$> concreteBits a <*> concreteBits b
concreteBits (PTuple es) = concat <$> traverse concreteBits es
concreteBits _ = Nothing

matchLeft :: LeftExpr -> LeftExpr -> Maybe [(Identifier, LeftExpr)]
matchLeft (PVar x) arg = Just [(x, arg)]
matchLeft (PDataType d1) (PDataType d2)
  | d1 == d2 = Just []
matchLeft (PCons p1 p2) (PCons a1 a2) = (++) <$> matchLeft p1 a1 <*> matchLeft p2 a2
matchLeft PNil PNil = Just []
matchLeft (PTuple ps) (PTuple as)
  | length ps == length as = concat <$> zipWithM matchLeft ps as
matchLeft _ _ = Nothing

applyBinds :: [(Identifier, LeftExpr)] -> Expr -> Expr
applyBinds binds expr = foldl (\e (x, le) -> substExpr x le e) expr binds

substExpr :: Identifier -> LeftExpr -> Expr -> Expr
substExpr name le (ELeftExpr e) = ELeftExpr (substLeft name le e)
substExpr name le (ELetExpr binds body) =
  ELetExpr (map substBind binds) body'
  where
    substBind (pat, rhs) = (pat, substExpr name le rhs)
    body'
      | any (patBinds name . fst) binds = body
      | otherwise = substExpr name le body
substExpr name le (ECase scrut arms) =
  ECase (substExpr name le scrut) (map substArm arms)
  where
    substArm (pat, leaf)
      | leftBinds name pat = (pat, leaf)
      | otherwise = (pat, substExpr name le leaf)

substLeft :: Identifier -> LeftExpr -> LeftExpr -> LeftExpr
substLeft name le (PVar y)
  | name == y = le
  | otherwise = PVar y
substLeft name le (PCons a b) = PCons (substLeft name le a) (substLeft name le b)
substLeft name le (PTuple es) = PTuple (map (substLeft name le) es)
substLeft name le (PAppFunction f a) = PAppFunction f (substLeft name le a)
substLeft name le (PBuiltin b a) = PBuiltin b (substLeft name le a)
substLeft _ _ other = other

patBinds :: Identifier -> Pattern -> Bool
patBinds name (PLeftExpr le) = leftBinds name le
patBinds _ PNoArg = False

leftBinds :: Identifier -> LeftExpr -> Bool
leftBinds name (PVar y) = name == y
leftBinds name (PCons a b) = leftBinds name a || leftBinds name b
leftBinds name (PTuple es) = any (leftBinds name) es
leftBinds _ _ = False

unifyExpr :: M.Map Identifier LeftExpr -> Expr -> Expr -> Maybe (M.Map Identifier LeftExpr)
unifyExpr sub (ELeftExpr a) (ELeftExpr b) = unifyLeft sub a b
unifyExpr sub (ELetExpr bs1 e1) (ELetExpr bs2 e2)
  | length bs1 == length bs2 = do
      sub' <- foldM unifyBind sub (zip bs1 bs2)
      unifyExpr sub' e1 e2
  where
    unifyBind s ((p1, r1), (p2, r2)) = do
      s' <- unifyExpr s r1 r2
      case (p1, p2) of
        (PNoArg, PNoArg) -> Just s'
        (PLeftExpr a, PLeftExpr b) -> unifyLeft s' a b
        _ -> Nothing
unifyExpr sub (ECase s1 arms1) (ECase s2 arms2)
  | length arms1 == length arms2 = do
      sub' <- unifyExpr sub s1 s2
      foldM (\s ((_, leaf1), (_, leaf2)) -> unifyExpr s leaf1 leaf2) sub' (zip arms1 arms2)
unifyExpr _ _ _ = Nothing

unifyLeft :: M.Map Identifier LeftExpr -> LeftExpr -> LeftExpr -> Maybe (M.Map Identifier LeftExpr)
unifyLeft sub a b = go (chase sub a) (chase sub b)
  where
    go (PBuiltin BMeas _) t
      | atomic t = Just sub
    go t (PBuiltin BMeas _)
      | atomic t = Just sub
    go (PBuiltin BMeasure _) _ = Just sub
    go _ (PBuiltin BMeasure _) = Just sub
    go (PVar x) t = bind sub x t
    go t (PVar x) = bind sub x t
    go (PDataType d1) (PDataType d2)
      | d1 == d2 = Just sub
      | otherwise = Nothing
    go (PCons a1 b1) (PCons a2 b2) = do
      sub' <- unifyLeft sub a1 a2
      unifyLeft sub' b1 b2
    go PNil PNil = Just sub
    go (PTuple xs) (PTuple ys) = unifyMany sub xs ys
    go (PAppFunction f x) (PAppFunction g y)
      | f == g = unifyLeft sub x y
    go (PAppFunctionNoArg f) (PAppFunctionNoArg g)
      | f == g = Just sub
    go (PBuiltin tag x) (PBuiltin tag' y)
      | tag == tag' = unifyLeft sub x y
    go _ _ = Nothing

    unifyMany s [] [] = Just s
    unifyMany s (x : xs) (y : ys) = do
      s' <- unifyLeft s x y
      unifyMany s' xs ys
    unifyMany _ _ _ = Nothing

    atomic (PCons _ _) = False
    atomic (PTuple _) = False
    atomic PNil = False
    atomic _ = True

bind :: M.Map Identifier LeftExpr -> Identifier -> LeftExpr -> Maybe (M.Map Identifier LeftExpr)
bind sub x t =
  case M.lookup x sub of
    Just t' -> unifyLeft sub t' t
    Nothing ->
      case chase sub t of
        PVar y | x == y -> Just sub
        t'
          | occurs sub x t' -> Nothing
          | otherwise -> Just (M.insert x t' sub)

chase :: M.Map Identifier LeftExpr -> LeftExpr -> LeftExpr
chase sub lExpr = go [] lExpr
  where
    go seen (PVar x)
      | x `elem` seen = PVar x
      | Just t <- M.lookup x sub = go (x : seen) t
    go _ other = other

occurs :: M.Map Identifier LeftExpr -> Identifier -> LeftExpr -> Bool
occurs sub x t =
  case chase sub t of
    PVar y -> x == y
    PCons a b -> occurs sub x a || occurs sub x b
    PTuple es -> any (occurs sub x) es
    PAppFunction _ a -> occurs sub x a
    PBuiltin _ a -> occurs sub x a
    _ -> False

inputType :: FunctionTypeExpression -> Maybe TypeExpr
inputType (TReversibleFunction t _) = Just t
inputType (TNonReversibleFunction t _) = Just t
inputType (TNonReversibleFunctionNoArg _) = Nothing