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
    variables :: Map.Map Identifier TypeExpr,
    liveVar :: [Identifier], 
    killedVar :: [Identifier], 
    bitCount :: Int,
    definedClauses :: Map.Map Identifier (TypedAST.Pattern, TypedAST.Expr) -- Used to check for case coverage
}


type TC a = StateT TCState (Either TypeError) a

runTC :: TC a -> Either TypeError a
runTC m = evalStateT m (TCState {
    declerations = mempty,
    variables = mempty,
    liveVar = [],
    killedVar = [],
    bitCount = 0,
    definedClauses = mempty
  })

throwTC :: TypeError -> TC a
throwTC = lift . Left
