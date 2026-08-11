-- | Resolve @main@ and inline nullary user functions before lowering.
module Compile.Inline (
  entryBody,
  inlineNullaryApps,
) where

import qualified Data.Map as Map
import Compile.Monad (Comp, DeclMap, unsupported)
import qualified TypedAST as T

-- | Require a single nullary clause; returns its RHS after inlining.
-- Builtin (ex @H@) functions are not inlined.
entryBody :: DeclMap -> T.Decl -> Comp T.Expr
entryBody decls decl = case T.declClauses decl of
  [T.FunClause {T.clauseParams = T.PNoArg, T.clauseRhs = rhs}] ->
    inlineNullaryApps decls rhs
  _ ->
    unsupported "main (or entry) must be a single nullary clause"

-- | Inline nullary user functions (@f@ with no args) in expression position.
-- Flattens nested nullary applications. Returning a new expression with all nullary applications inlined.
inlineNullaryApps :: DeclMap -> T.Expr -> Comp T.Expr
inlineNullaryApps decls = goExpr
  where
    goExpr = \case
      T.ELetExpr binds body -> do
        binds' <- traverse (\(p, e) -> (p,) <$> goExpr e) binds
        T.ELetExpr binds' <$> goExpr body
      T.ECase {} ->
        unsupported "case (deferred measurement is Phase 3)"
      T.ELeftExpr (T.PAppFunctionNoArg name) -> inlineNullary name
      T.ELeftExpr le -> T.ELeftExpr <$> goLeft le

    inlineNullary name =
      case Map.lookup name decls of
        Just d ->
          case T.declClauses d of
            [T.FunClause {T.clauseParams = T.PNoArg, T.clauseRhs = rhs}] ->
              goExpr rhs
            _ ->
              unsupported $
                "cannot inline non-nullary or multi-clause function: " ++ name
        Nothing -> -- Should not happen if the TC is correct.
          unsupported $ "unknown nullary function: " ++ name

    goLeft = \case
      T.PAppFunctionNoArg name ->
        -- Nested nullary in a left-expr position: inline, must yield a left-expr.
        inlineNullary name >>= \case
          T.ELeftExpr le -> goLeft le
          e ->
            unsupported $
              "nullary " ++ name ++ " used where a left-expression is required: " ++ show e
      T.PAppFunction f arg -> T.PAppFunction f <$> goLeft arg
      T.PCons a b -> T.PCons <$> goLeft a <*> goLeft b
      T.PTuple xs -> T.PTuple <$> traverse goLeft xs
      other -> pure other
