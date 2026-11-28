module TypeCheck.CaseChecker (
  checkDeclCoverage,
  checkPatternCoverage,
) where

import TypedAST
import TypeCheck.Error (TypeError (..))
import TypeCheck.Monad (TC, TCState (..), throwTC)
import Types (Bit (..))
import qualified Data.Map as M
import Control.Monad (when, zipWithM)
import Control.Monad.State (gets)
import Data.List (transpose)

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


inputType :: FunctionTypeExpression -> Maybe TypeExpr
inputType (TReversibleFunction t _) = Just t
inputType (TNonReversibleFunction t _) = Just t
inputType (TNonReversibleFunctionNoArg _) = Nothing

--------------------------------------------------------------------------------
-- Exhaustive and orthogonality checking of patterns
--------------------------------------------------------------------------------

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
  when (mixedColumn arms) $
    throwTC InexhaustiveArms
  when (bitWidthNum < 0 || sum (map coverage arms) /= (2 ^ bitWidthNum :: Integer)) $
    throwTC InexhaustiveArms
  where
    picks [] = []
    picks (y : ys) = (y, ys) : picks ys

-- Number of classical bits
bitWidth :: TypeExpr -> Integer
bitWidth (TPrim TBit) = 1
bitWidth (TVec (TPrim TBit) n) = n
bitWidth (TTuple ts) = sum (map bitWidth ts)
bitWidth _ = 0

-- A cased bit is a literal in every arm
mixedColumn :: [BitPrefix] -> Bool
mixedColumn arms =
  any mixes (transpose [xs | BitPrefix xs <- arms])
  where
    mixes col = any isLiteral col && any isWildcard col
    isLiteral (Literal _) = True
    isLiteral Wildcard = False
    isWildcard Wildcard = True
    isWildcard (Literal _) = False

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
bitSlots (TTuple ts) (PTuple es)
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

checkResults :: [Expr] -> TC [Expr]
checkResults rhss = do
  reduced <- traverse (reduceExpr []) rhss
  mapM_ expand reduced
  pure reduced

--------------------------
-- Orthogonality checking:
--------------------------

-- Expands expression to every value it can produce
expand :: Expr -> TC [LeftExpr]
expand (ELeftExpr le) = pure [le]
expand (ECase scrut arms) = do
  _ <- expand scrut
  armLeaves <- traverse (expand . snd) arms
  checkLeaves (concat armLeaves)
  pure (concat armLeaves)
expand (ELetExpr (pat, rhs) body) = do
  rhsLeaves <- expand rhs
  outs <- fmap concat $ traverse (expandSubst pat body) rhsLeaves
  checkLeaves outs
  pure outs

expandSubst :: Pattern -> Expr -> LeftExpr -> TC [LeftExpr]
expandSubst (PLeftExpr p) body le = do
  reduced <- reduceExpr [] (applySimul (bind p le) body)
  expand reduced
expandSubst PNoArg body _ = expand body

bind :: LeftExpr -> LeftExpr -> [(Identifier, LeftExpr)]
bind (PVar x) le = [(x, le)]
bind (PTuple ps) (PTuple ls)
  | length ps == length ls = concat (zipWith bind ps ls)
bind (PCons p ps) (PCons l ls) = bind p l ++ bind ps ls
bind _ _ = []

applySimul :: [(Identifier, LeftExpr)] -> Expr -> Expr
applySimul binds expr = applyBinds toVal (applyBinds toTemp expr)
  where
    temps = ["##" ++ show i | i <- [0 .. length binds - 1]]
    toTemp = zip (map fst binds) (map PVar temps)
    toVal = zip temps (map snd binds)

checkLeaves :: [LeftExpr] -> TC ()
checkLeaves leaves
  | anyOverlap = throwTC OverlappingArms
  | otherwise  = pure ()
  where
    slots = map slot leaves
    anyOverlap = or [compatible a b | (a, b) <- pairs slots]

    pairs [] = []
    pairs (x : xs) = map (x,) xs ++ pairs xs

data Atom = Lit Bit | Other 
  deriving (Eq, Show)

slot :: LeftExpr -> [Atom]
slot (PTuple es) = concatMap slot es
slot (PCons a b) = slot a ++ slot b
slot PNil = []
slot (PDataType (LitBit b)) = [Lit b]
slot _ = [Other]

compatible :: [Atom] -> [Atom] -> Bool
compatible as bs = and (zipWith ok as bs)
  where
    ok (Lit x) (Lit y) = x == y
    ok _ _ = True


-------------
-- Reduction:
-------------

reduceExpr :: Seen -> Expr -> TC Expr
reduceExpr seen (ELeftExpr le) = ELeftExpr <$> reduceLeft seen le
reduceExpr seen (ELetExpr (pat, rhs) body) = do
  rhs' <- reduceExpr seen rhs
  case (pat, rhs') of
    (PLeftExpr p, ELeftExpr le)
      | Just bindings <- matchLeft p le ->
          reduceExpr seen (applyBinds bindings body)
    _ -> do
      body' <- reduceExpr seen body
      pure (ELetExpr (pat, rhs') body')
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
reduceLeft seen (PUncall e) = PUncall <$> reduceModifiedFunc seen e
reduceLeft seen (PCtrl e) = PCtrl <$> reduceModifiedFunc seen e
reduceLeft seen (PLift e) = PLift <$> reduceModifiedFunc seen e
reduceLeft _ other = pure other

reduceModifiedFunc :: Seen -> LeftExpr -> TC LeftExpr
reduceModifiedFunc seen (PUncall e) = PUncall <$> reduceModifiedFunc seen e
reduceModifiedFunc seen (PCtrl e) = PCtrl <$> reduceModifiedFunc seen e
reduceModifiedFunc seen (PLift e) = PLift <$> reduceModifiedFunc seen e
reduceModifiedFunc seen (PAppFunction name arg) = PAppFunction name <$> reduceLeft seen arg
reduceModifiedFunc seen (PBuiltin b arg) = PBuiltin b <$> reduceLeft seen arg
reduceModifiedFunc _ e = pure e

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
substExpr name le (ELetExpr (pat, rhs) body) =
  let body' = if patBinds name pat then body else substExpr name le body
  in ELetExpr (pat, substExpr name le rhs) body'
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
substLeft name le (PUncall e) = PUncall (substLeft name le e)
substLeft name le (PCtrl e) = PCtrl (substLeft name le e)
substLeft name le (PLift e) = PLift (substLeft name le e)
substLeft _ _ other = other

patBinds :: Identifier -> Pattern -> Bool
patBinds name (PLeftExpr le) = leftBinds name le
patBinds _ PNoArg = False

leftBinds :: Identifier -> LeftExpr -> Bool
leftBinds name (PVar y) = name == y
leftBinds name (PCons a b) = leftBinds name a || leftBinds name b
leftBinds name (PTuple es) = any (leftBinds name) es
leftBinds _ _ = False

