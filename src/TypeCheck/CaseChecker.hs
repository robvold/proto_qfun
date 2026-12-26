module TypeCheck.CaseChecker (
  checkDeclCoverage,
) where

import Control.Monad (void)
import TypeCheck.Error (TypeError (..))
import TypeCheck.Monad (TC, TCState (..), throwTC)
import TypedAST
import Types (Bit (..))


checkDeclCoverage :: Decl -> TC Decl
checkDeclCoverage decl = do
  rhs' <- checkResult (declRhs decl)
  pure decl { declRhs = rhs' }

checkResult :: Expr -> TC Expr
checkResult rhs = do
  --reduced <- reduceExpr rhs
  void $ expand rhs
  pure rhs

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
expand (ELetExpr (_, rhs) body) = do
  _ <- expand rhs
  expand body
-- expand (ELetExpr (pat, rhs) body) = do
--   rhsLeaves <- expand rhs
--   outs <- fmap concat $ traverse (expandSubst pat body) rhsLeaves
--   checkLeaves outs
--   pure outs

-- expandSubst :: Pattern -> Expr -> LeftExpr -> TC [LeftExpr]
-- expandSubst (PLeftExpr p) body le = do
--   reduced <- reduceExpr (applySimul (bind p le) body)
--   expand reduced
-- expandSubst PNoArg body _ = expand body

-- bind :: LeftExpr -> LeftExpr -> [(Identifier, LeftExpr)]
-- bind (PVar x) le = [(x, le)]
-- bind (PTuple ps) (PTuple ls)
--   | length ps == length ls = concat (zipWith bind ps ls)
-- bind (PCons p ps) (PCons l ls) = bind p l ++ bind ps ls
-- bind _ _ = []

-- applySimul :: [(Identifier, LeftExpr)] -> Expr -> Expr
-- applySimul binds expr = applyBinds toVal (applyBinds toTemp expr)
--   where
--     temps = ["##" ++ show i | i <- [0 .. length binds - 1]]
--     toTemp = zip (map fst binds) (map PVar temps)
--     toVal = zip temps (map snd binds)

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

-- reduceExpr :: Expr -> TC Expr
-- reduceExpr (ELeftExpr le) = ELeftExpr <$> reduceLeft le
-- reduceExpr (ELetExpr (pat, rhs) body) = do
--   rhs' <- reduceExpr rhs
--   case (pat, rhs') of
--     (PLeftExpr p, ELeftExpr le)
--       | Just bindings <- matchLeft p le ->
--           reduceExpr (applyBinds bindings body)
--     _ -> do
--       body' <- reduceExpr body
--       pure (ELetExpr (pat, rhs') body')
-- reduceExpr (ECase scrut arm0 arm1) = do
--   scrut' <- reduceExpr scrut
--   case scrut' of
--     ELeftExpr (PDataType (LitBit (Bit False))) -> reduceExpr arm0
--     ELeftExpr (PDataType (LitBit (Bit True)))  -> reduceExpr arm1
--     _ -> ECase scrut' <$> reduceExpr arm0 <*> reduceExpr arm1

-- reduceLeft :: LeftExpr -> TC LeftExpr
-- reduceLeft (PBuiltin b arg) = do
--   arg' <- reduceLeft arg
--   case (b, arg') of
--     (BNot, PDataType (LitBit (Bit x))) -> 
--       pure (PDataType (LitBit (Bit (not x))))
--     _ -> pure (PBuiltin b arg')
-- reduceLeft (PAppFunction name arg) = do
--   arg' <- reduceLeft arg
--   clause <- gets (M.lookup name . definedClauses)
--   case matchingClause arg' =<< clause of
--     Just (binds, rhs) -> do
--       reduced <- reduceExpr (applyBinds binds rhs)
--       case reduced of
--         ELeftExpr le -> pure le
--         _ -> pure (PAppFunction name arg') -- Application that cannot be reduced further
--     _ -> pure (PAppFunction name arg')
-- reduceLeft (PCons a b) = PCons <$> reduceLeft a <*> reduceLeft b
-- reduceLeft (PTuple es) = PTuple <$> traverse reduceLeft es
-- reduceLeft (PUncall "not" arg) = reduceLeft (PBuiltin BNot arg)
-- reduceLeft (PUncall name arg) = PUncall name <$> reduceLeft arg
-- reduceLeft (PCtrl name arg) = PCtrl name <$> reduceLeft arg
-- reduceLeft (PLift name arg) = PLift name <$> reduceLeft arg
-- reduceLeft other = pure other

-- matchingClause :: LeftExpr -> (Pattern, Expr) -> Maybe ([(Identifier, LeftExpr)], Expr)
-- matchingClause arg (PLeftExpr pat, rhs) =
--   fmap (, rhs) (matchLeft pat arg)
-- matchingClause _ (PNoArg, _) = Nothing

-- matchLeft :: LeftExpr -> LeftExpr -> Maybe [(Identifier, LeftExpr)]
-- matchLeft (PVar x) arg = Just [(x, arg)]
-- matchLeft (PDataType d1) (PDataType d2)
--   | d1 == d2 = Just []
-- matchLeft (PCons p1 p2) (PCons a1 a2) = (++) <$> matchLeft p1 a1 <*> matchLeft p2 a2
-- matchLeft PNil PNil = Just []
-- matchLeft (PTuple ps) (PTuple as)
--   | length ps == length as = concat <$> zipWithM matchLeft ps as
-- matchLeft _ _ = Nothing

-- applyBinds :: [(Identifier, LeftExpr)] -> Expr -> Expr
-- applyBinds binds expr = foldl (\e (x, le) -> substExpr x le e) expr binds

-- substExpr :: Identifier -> LeftExpr -> Expr -> Expr
-- substExpr name le (ELeftExpr e) = ELeftExpr (substLeft name le e)
-- substExpr name le (ELetExpr (pat, rhs) body) =
--   let body' = if patBinds name pat then body else substExpr name le body
--    in ELetExpr (pat, substExpr name le rhs) body'
-- substExpr name le (ECase scrut arm0 arm1) =
--   ECase (substExpr name le scrut) (substExpr name le arm0) (substExpr name le arm1)

-- substLeft :: Identifier -> LeftExpr -> LeftExpr -> LeftExpr
-- substLeft name le (PVar y)
--   | name == y = le
--   | otherwise = PVar y
-- substLeft name le (PCons a b) = PCons (substLeft name le a) (substLeft name le b)
-- substLeft name le (PTuple es) = PTuple (map (substLeft name le) es)
-- substLeft name le (PAppFunction f a) = PAppFunction f (substLeft name le a)
-- substLeft name le (PBuiltin b a) = PBuiltin b (substLeft name le a)
-- substLeft name le (PUncall f a) = PUncall f (substLeft name le a)
-- substLeft name le (PCtrl f a) = PCtrl f (substLeft name le a)
-- substLeft name le (PLift f a) = PLift f (substLeft name le a)
-- substLeft _ _ other = other

-- patBinds :: Identifier -> Pattern -> Bool
-- patBinds name (PLeftExpr le) = leftBinds name le
-- patBinds _ PNoArg = False

-- leftBinds :: Identifier -> LeftExpr -> Bool
-- leftBinds name (PVar y) = name == y
-- leftBinds name (PCons a b) = leftBinds name a || leftBinds name b
-- leftBinds name (PTuple es) = any (leftBinds name) es
-- leftBinds _ _ = False
