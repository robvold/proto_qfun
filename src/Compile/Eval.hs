-- | Run a compiled HQP program with the statevector backend.
module Compile.Eval (
  EvalResult (..),
  defaultRng,
  evalProgram,
  evalProgramWith,
) where

import HQP.QOp.Syntax (Program, Step (..), op_qubits)
import qualified HQP.QOp.StatevectorSemantics as SV

-- | Infinite stream; HQP consumes one Double per single-qubit measure.
-- Fixed so tests are reproducible (not @System.Random@).
defaultRng :: [Double]
defaultRng = cycle [0.13, 0.37, 0.59, 0.81, 0.07, 0.44, 0.66, 0.92]

data EvalResult = EvalResult
  { evalOutcomes :: [Bool] -- HQP: newest measurement first
  }
  deriving (Eq, Show)

-- | @|0…0⟩@, then @evalProg@ with 'defaultRng'.
evalProgram :: Program -> Either String EvalResult
evalProgram = evalProgramWith defaultRng

evalProgramWith :: [Double] -> Program -> Either String EvalResult
evalProgramWith rng steps = do
  n <- inferWidth steps
  let psi0 = SV.ket (replicate n 0)
      (_psi, outcomes, _rng') = SV.evalProg steps psi0 rng
  pure $ EvalResult outcomes

-- | Infer the width of the register from the program.
inferWidth :: Program -> Either String Int
inferWidth [] = Left "empty HQP program"
inferWidth steps = case unitaryWidths steps of
  n : ns
    | all (== n) ns -> Right n
    | otherwise -> Left "Unitary steps have mixed widths"
  [] -> case concat [ws | Measure ws <- steps] of
    [] -> Left "cannot infer register width"
    ks -> Right (maximum ks + 1)

-- | Get the width of each unitary in the program.
unitaryWidths :: Program -> [Int]
unitaryWidths steps = [op_qubits u | Unitary u <- steps]
