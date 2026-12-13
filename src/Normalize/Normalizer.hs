-- | Syntactic normalization from surface AST to the 1-bit case core.
module Normalize.Normalizer (
  normalize,
) where

import AST
import Control.Monad (zipWithM)
import Normalize.Monad
import Normalize.Error


-- | Normalize a surface program to single-clause declarations, nested lets,
-- and 1-bit binary case expressions.
normalize :: Program -> Either NormalizeError Program
normalize (Program decls) = runNorm (Program <$> mapM normDecl decls)

normDecl :: Decl -> Norm Decl
normDecl decl = do
  clause <- normClauses (declIdentifier decl) (declClauses decl)
  pure decl {declClauses = [clause]}

normClauses :: Identifier -> [FunClause] -> Norm FunClause
normClauses name [] = throwN (EmptyDeclClauses name)
normClauses _ [FunClause pat rhs] = FunClause pat <$> normExpr rhs
normClauses name clauses = do
  arms <- mapM (clauseToArm name) clauses
  arg <- freshName
  body <- normCase (ELeftExpr (PName arg)) arms
  pure (FunClause (PLeftExpr (PName arg)) body)

clauseToArm :: Identifier -> FunClause -> Norm (LeftExpr, Expr)
clauseToArm _ (FunClause (PLeftExpr p) rhs) = (,) p <$> normExpr rhs
clauseToArm name (FunClause PNoArg _) = throwN (InvalidClauseArity name)

normExpr :: Expr -> Norm Expr
normExpr (ELeftExpr le) = pure (ELeftExpr le)
normExpr (ELet bindings body) = do
  bindings' <- mapM (\(p, rhs) -> (,) p <$> normExpr rhs) bindings
  foldr (\b acc -> ELet [b] acc) <$> normExpr body <*> pure bindings'
normExpr (ECase scrut arms) = do
  scrut' <- normExpr scrut
  arms' <- mapM (\(p, rhs) -> (,) p <$> normExpr rhs) arms
  normCase scrut' arms'

normCase :: Expr -> [(LeftExpr, Expr)] -> Norm Expr
normCase _ [] = throwN EmptyCase
normCase scrut [(PBitLit 0, e0), (PBitLit 1, e1)] =
  pure (ECase scrut [(PBitLit 0, e0), (PBitLit 1, e1)])
normCase scrut [(PBitLit 1, e1), (PBitLit 0, e0)] =
  pure (ECase scrut [(PBitLit 0, e0), (PBitLit 1, e1)])
normCase scrut ((pat0, body0) : rest) = do
  (letPat, bitVars) <- patternTemplate pat0
  rows <- mapM (\(p, body) -> (,) <$> extractBits pat0 p <*> pure body) ((pat0, body0) : rest)
  ELet [(letPat, scrut)] <$> nestBits bitVars rows

-- | Replace bit literals in a pattern with fresh names, returning the let
-- pattern and the fresh bit-variable names in left-to-right order.
patternTemplate :: LeftExpr -> Norm (LeftExpr, [Identifier])
patternTemplate (PBitLit _) = do
  v <- freshName
  pure (PName v, [v])
patternTemplate (PName x) = pure (PName x, [])
patternTemplate PNil = pure (PNil, [])
patternTemplate (PCons a b) = do
  (a', vs1) <- patternTemplate a
  (b', vs2) <- patternTemplate b
  pure (PCons a' b', vs1 ++ vs2)
patternTemplate (PTuple ps) = do
  parts <- mapM patternTemplate ps
  pure (PTuple (map fst parts), concatMap snd parts)
patternTemplate _ =
  throwN (InvalidCasePattern "unsupported construct in case pattern")

-- | Check that an arm pattern matches the template shape and extract its bits.
extractBits :: LeftExpr -> LeftExpr -> Norm [Integer]
extractBits (PBitLit _) (PBitLit b) = pure [b]
extractBits (PName x) (PName y) | x == y = pure []
extractBits PNil PNil = pure []
extractBits (PCons a1 b1) (PCons a2 b2) =
  (++) <$> extractBits a1 a2 <*> extractBits b1 b2
extractBits (PTuple ps1) (PTuple ps2)
  | length ps1 == length ps2 = concat <$> zipWithM extractBits ps1 ps2
extractBits _ _ =
  throwN (InvalidCasePattern "case arms must share the same pattern shape and variable names")

nestBits :: [Identifier] -> [([Integer], Expr)] -> Norm Expr
nestBits [] [([], body)] = pure body
nestBits [] _ = throwN (InvalidCasePattern "overlapping case arms")
nestBits (v : vs) rows = do
  splitRows <- mapM popBit rows
  let bad = [b | (b, _, _) <- splitRows, b /= 0 && b /= 1]
      rows0 = [(bs, body) | (0, bs, body) <- splitRows]
      rows1 = [(bs, body) | (1, bs, body) <- splitRows]
  case bad of
    b : _ -> throwN (InvalidCasePattern ("bit literal must be 0 or 1, got " ++ show b))
    []
      | null rows0 || null rows1 ->
          throwN (InvalidCasePattern "case requires both 0 and 1 arms")
      | otherwise -> do
          arm0 <- nestBits vs rows0
          arm1 <- nestBits vs rows1
          pure (ECase (ELeftExpr (PName v)) [(PBitLit 0, arm0), (PBitLit 1, arm1)])
  where
    popBit (b : bs, body) = pure (b, bs, body)
    popBit ([], _) = throwN (InvalidCasePattern "bit pattern length mismatch")
