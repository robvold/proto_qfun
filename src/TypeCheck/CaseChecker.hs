module TypeCheck.CaseChecker (
  checkDeclPatterns,
  checkPatternCoverage,
) where

import TypedAST
import TypeCheck.Error (TypeError (..))
import TypeCheck.Monad (TC, TCState (..), throwTC)
import Types (Bit (..))
import qualified Data.Map as M
import Data.Maybe (isJust, listToMaybe)
import Control.Monad (when, foldM)
import Control.Monad.State (gets)


--------------------------------------------------------------------------------
-- Exported functions
--------------------------------------------------------------------------------

checkDeclPatterns :: Decl -> TC ()
checkDeclPatterns decl =
  checkPatternCoverage inType patternList rhsList
  where
    clauses = declClauses decl
    patternList = map clauseParams clauses
    rhsList = map clauseRhs clauses
    inType = inputType (declType decl)

-- Patterns and results of one case, or of one declaration's clauses.
checkPatternCoverage :: Maybe TypeExpr -> [Pattern] -> [Expr] -> TC ()
checkPatternCoverage mInput pats rhss = do
  checkPatterns mInput pats
  checkResults rhss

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


-- Input type of a -> or <-> declaration. Nullary decls have none.
inputType :: FunctionTypeExpression -> Maybe TypeExpr
inputType (TReversibleFunction t _) = Just t
inputType (TNonReversibleFunction t _) = Just t
inputType (TNonReversibleFunctionNoArg _) = Nothing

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

checkResults :: [Expr] -> TC ()
checkResults rhss = do
  leaves <- traverse reduceExpr (concatMap flatten rhss)
  when (anyOverlap leaves) $
    throwTC OverlappingArms
  where
    -- Nested case becomes one leaf per arm. A let stays wrapped around its leaf.
    flatten (ECase _ arms) = concatMap (flatten . snd) arms
    flatten e = [e]

    anyOverlap [] = False
    anyOverlap (e : es) = any (\e' -> isJust (unifyExpr M.empty e e')) es || anyOverlap es

-- A call reduces only when its argument is a literal bit and a clause of that
-- function maps that bit to a left-expression. meas is not a clause, so it stays.
reduceExpr :: Expr -> TC Expr
reduceExpr (ELeftExpr le) = ELeftExpr <$> reduceLeft [] le
reduceExpr (ELetExpr binds body) = do
  binds' <- traverse (\(pat, rhs) -> (,) pat <$> reduceExpr rhs) binds
  body' <- reduceExpr body
  pure (ELetExpr binds' body')
reduceExpr (ECase scrut arms) = do
  scrut' <- reduceExpr scrut
  arms' <- traverse (\(pat, body) -> (,) pat <$> reduceExpr body) arms
  pure (ECase scrut' arms')

reduceLeft :: [(Identifier, Bool)] -> LeftExpr -> TC LeftExpr
reduceLeft seen (PAppFunction name arg) = do
  arg' <- reduceLeft seen arg
  isId <- identityClause name
  if isId
    then pure arg'
    else case arg' of
      PDataType (LitBit (Bit b))
        | (name, b) `notElem` seen -> do
            clause <- literalClause name b
            case clause of
              Just le -> reduceLeft ((name, b) : seen) le
              Nothing -> pure (PAppFunction name arg')
      _ -> pure (PAppFunction name arg')
reduceLeft seen (PCons a b) = PCons <$> reduceLeft seen a <*> reduceLeft seen b
reduceLeft seen (PTuple es) = PTuple <$> traverse (reduceLeft seen) es
reduceLeft _ other = pure other

-- `idq qs = qs` is the argument itself. Wrapping a result in it changes nothing.
identityClause :: Identifier -> TC Bool
identityClause name = do
  clauses <- gets (M.lookup name . definedClauses)
  pure $ case clauses of
    Just [FunClause (PLeftExpr (PVar x)) (ELeftExpr (PVar y))] -> x == y
    _ -> False

-- Clause `f 1 = 0` gives the literal left-expression for argument 1.
literalClause :: Identifier -> Bool -> TC (Maybe LeftExpr)
literalClause name b = do
  clauses <- gets (M.lookup name . definedClauses)
  pure $ case clauses of
    Nothing -> Nothing
    Just cs -> listToMaybe (matching cs)
  where
    matching cs =
      [ le
      | FunClause (PLeftExpr (PDataType (LitBit (Bit b')))) (ELeftExpr le) <- cs
      , b' == b
      ]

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
unifyExpr sub (ECase s1 as1) (ECase s2 as2)
  | length as1 == length as2 = do
      sub' <- unifyExpr sub s1 s2
      foldM unifyArm sub' (zip as1 as2)
  where
    unifyArm s ((p1, e1), (p2, e2)) = do
      s' <- unifyLeft s p1 p2
      unifyExpr s' e1 e2
unifyExpr _ _ _ = Nothing

unifyLeft :: M.Map Identifier LeftExpr -> LeftExpr -> LeftExpr -> Maybe (M.Map Identifier LeftExpr)
unifyLeft sub a b = go (chase sub a) (chase sub b)
  where
    go (PAppFunction "meas" _) t
      | atomic t = Just sub
    go t (PAppFunction "meas" _)
      | atomic t = Just sub
    go (PAppFunction "measure" _) _ = Just sub
    go _ (PAppFunction "measure" _) = Just sub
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
    _ -> False

