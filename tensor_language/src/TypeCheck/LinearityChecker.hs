module TypeCheck.LinearityChecker (
  checkLinearity,
) where

import qualified TypedAST as T
import TypeCheck.Monad (TC)

checkLinearity :: T.Program -> TC ()
checkLinearity _program = pure ()