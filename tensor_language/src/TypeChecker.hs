module TypeChecker() where

-- typeCheck :: Program -> Either String Program
-- typeCheck program = do
--   let fenv = fenvFromProgram program
--   let vars = varsFromProgram program
--   let (program', vars') = runTC program vars fenv
--   return program'