module Normalize.Monad (
  Norm,
  runNorm,
  throwN,
  freshName,
) where

import Control.Monad.State (StateT, evalStateT, get, lift, put)
import AST (Identifier)
import Normalize.Error

type Norm a = StateT Int (Either NormalizeError) a

runNorm :: Norm a -> Either NormalizeError a
runNorm m = evalStateT m 0

throwN :: NormalizeError -> Norm a
throwN = lift . Left

freshName :: Norm Identifier
freshName = do
  n <- get
  put (n + 1)
  pure ("#" ++ show n)