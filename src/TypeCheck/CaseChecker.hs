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
  let inType = inputType (declType decl)
  checkPatternCoverage inType [declParam decl]
  rhs' <- checkResult (declRhs decl)
  pure decl { declRhs = rhs' }


checkPatternCoverage :: Maybe TypeExpr -> [Pattern] -> TC ()
checkPatternCoverage mInput pats =
  checkPatterns mInput pats

--------------------------------------------------------------------------------
-- Helper functions
--------------------------------------------------------------------------------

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

--------------------------
-- Pattern slotting:
--------------------------

data PatternElement = Literal Bool | Wildcard
data BitPrefix = BitPrefix [PatternElement]

bitArm :: TypeExpr -> Pattern -> Maybe BitPrefix
bitArm ty (PLeftExpr le) = bitSlots ty le
bitArm _ PNoArg = Nothing

-- Returns the slots given the pattern and the type of the pattern.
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

checkResult :: Expr -> TC Expr
checkResult rhs = do
  reduced <- reduceExpr rhs
  _ <- expand reduced
  pure reduced

--------------------------
-- Orthogonality checking:
--------------------------

-- Expands expression to every value it can produce
expand :: Expr -> TC [LeftExpr]
expand (ELeftExpr le) = pure [le]
expand (ECase scrut arm0 arm1) = do
  _ <- expand scrut
  leaves0 <- expand arm0
  leaves1 <- expand arm1
  let allLeaves = leaves0 ++ leaves1
  checkLeaves allLeaves
  pure allLeaves
expand (ELetExpr (pat, rhs) body) = do
  rhsLeaves <- expand rhs
  outs <- fmap concat $ traverse (expandSubst pat body) rhsLeaves
  checkLeaves outs
  pure outs

expandSubst :: Pattern -> Expr -> LeftExpr -> TC [LeftExpr]
expandSubst (PLeftExpr p) body le = do
  reduced <- reduceExpr (applySimul (bind p le) body)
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

reduceExpr :: Expr -> TC Expr
reduceExpr (ELeftExpr le) = ELeftExpr <$> reduceLeft le
reduceExpr (ELetExpr (pat, rhs) body) = do
  rhs' <- reduceExpr rhs
  case (pat, rhs') of
    (PLeftExpr p, ELeftExpr le)
      | Just bindings <- matchLeft p le ->
          reduceExpr (applyBinds bindings body)
    _ -> do
      body' <- reduceExpr body
      pure (ELetExpr (pat, rhs') body')
reduceExpr (ECase scrut arm0 arm1) = do
  scrut' <- reduceExpr scrut
  case scrut' of
    ELeftExpr (PDataType (LitBit (Bit False))) -> reduceExpr arm0
    ELeftExpr (PDataType (LitBit (Bit True)))  -> reduceExpr arm1
    _ -> ECase scrut' <$> reduceExpr arm0 <*> reduceExpr arm1


reduceLeft :: LeftExpr -> TC LeftExpr
reduceLeft (PBuiltin b arg) = PBuiltin b <$> reduceLeft arg
reduceLeft (PAppFunction name arg) = do
  arg' <- reduceLeft arg
  clause <- gets (M.lookup name . definedClauses)
  case matchingClause arg' =<< clause of
    Just (binds, rhs) -> do
          reduced <- reduceExpr (applyBinds binds rhs)
          case reduced of
            ELeftExpr le -> pure le
            _ -> pure (PAppFunction name arg') -- Application that cannot be reduced further
    _ -> pure (PAppFunction name arg')
reduceLeft (PCons a b) = PCons <$> reduceLeft a <*> reduceLeft b
reduceLeft (PTuple es) = PTuple <$> traverse (reduceLeft) es
reduceLeft (PUncall name arg) = PUncall name <$> reduceLeft arg
reduceLeft (PCtrl name arg) = PCtrl name <$> reduceLeft arg
reduceLeft (PLift name arg) = PLift name <$> reduceLeft arg
reduceLeft other = pure other

matchingClause :: LeftExpr -> (Pattern, Expr) -> Maybe ([(Identifier, LeftExpr)], Expr)
matchingClause arg (PLeftExpr pat, rhs) =
  fmap (, rhs) (matchLeft pat arg)
matchingClause _ (PNoArg, _) = Nothing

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
substExpr name le (ECase scrut arm0 arm1) =
  ECase (substExpr name le scrut) (substExpr name le arm0) (substExpr name le arm1)

substLeft :: Identifier -> LeftExpr -> LeftExpr -> LeftExpr
substLeft name le (PVar y)
  | name == y = le
  | otherwise = PVar y
substLeft name le (PCons a b) = PCons (substLeft name le a) (substLeft name le b)
substLeft name le (PTuple es) = PTuple (map (substLeft name le) es)
substLeft name le (PAppFunction f a) = PAppFunction f (substLeft name le a)
substLeft name le (PBuiltin b a) = PBuiltin b (substLeft name le a)
substLeft name le (PUncall f a) = PUncall f (substLeft name le a)
substLeft name le (PCtrl f a) = PCtrl f (substLeft name le a)
substLeft name le (PLift f a) = PLift f (substLeft name le a)
substLeft _ _ other = other

patBinds :: Identifier -> Pattern -> Bool
patBinds name (PLeftExpr le) = leftBinds name le
patBinds _ PNoArg = False

leftBinds :: Identifier -> LeftExpr -> Bool
leftBinds name (PVar y) = name == y
leftBinds name (PCons a b) = leftBinds name a || leftBinds name b
leftBinds name (PTuple es) = any (leftBinds name) es
leftBinds _ _ = False

