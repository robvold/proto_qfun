module TypeCheck.Monad (
  TCState (..),
  TC,
  runTC,
  throwTC,
) where

import AST (Identifier, FunctionTypeExpression, TypeExpr)
import qualified TypedAST
import qualified Data.Map as Map
import Control.Monad.State
import TypeCheck.Error (TypeError)

data TCState = TCState {
    declerations :: Map.Map Identifier FunctionTypeExpression,
    variables :: Map.Map Identifier TypeExpr, -- variables, with types
    liveVar :: [Identifier], -- live variables
    killedVar :: [Identifier], -- killed variables
    inReversibleContext :: Bool, -- True while checking a <-> function body
    usedNonReversible :: Bool, -- True if a -> body called a non-reversible function
    definedClauses :: Map.Map Identifier [TypedAST.FunClause] -- typed clauses of decls checked so far
}


type TC a = StateT TCState (Either TypeError) a

runTC :: TC a -> Either TypeError a
runTC m = evalStateT m (TCState {
    declerations = mempty,
    variables = mempty,
    liveVar = [],
    killedVar = [],
    inReversibleContext = False,
    usedNonReversible = False,
    definedClauses = mempty
  })

throwTC :: TypeError -> TC a
throwTC = lift . Left
