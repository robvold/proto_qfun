module TypeCheck.Monad (
  TCState (..),
  TypeError (..),
  TC,
  runTC,
  throwTC,
) where

import AST (Identifier, FunctionTypeExpression, TypeExpr)
import qualified Data.Map as Map
import Control.Monad.State

data TCState = TCState {
    declerations :: Map.Map Identifier FunctionTypeExpression,
    liveVar :: Map.Map Identifier TypeExpr, -- live variables
    killedVar :: [Identifier] -- killed variables
}


data TypeError 
  = FunctionArgumentTypeError String 
  | LienarityError String
  | DuplicateIdentifierError String
    deriving (Show)

type TC a = StateT TCState (Either TypeError) a

runTC :: TC a -> Either TypeError a
runTC m = evalStateT m (TCState {declerations = mempty, liveVar = mempty, killedVar = []})

throwTC :: TypeError -> TC a
throwTC = lift . Left
