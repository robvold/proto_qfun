module Main (Exp(..)) where
import Data.Complex
import Data.Matrix
-- Design:
-- A matrix is a 2x2 matrix working on one qubit
-- Need notion of values 
-- When to check for that matrix is valid? Implement special (dependent) type for it? Or just have it as 

-- Man må kunne nummerere qubitsa og matrisene for å vite hvor de ligger

-- Code from January:
-- data Line 
--     = SingleLine 

-- data Data    
--     = Qubit Complex Double -- Need some numbering?
--     | Bit Bool -- False = 0 | True = 1
--     | TensorProd Bit Qubit

-- data Operation
--     = Matrix -- Muligens bruk library for dette
--     | CtrlMat Operation
--     | TensorProd Operation Operation


data SingleQubitGate
    = X | Y | Z | H | SX --Potetially add other single qubit gates like arbritrary rotation, or adjoint of another gate

data MultiQubitGate
    = Ctrl MultiQubitGate
    | Tensor MultiQubitGate MultiQubitGate
    | SQG SingleQubitGate -- Single Qubit Gate so you can directly get 

data Steps
    = QGates Steps MultiQubitGate -- Appends a gate to the end of the current circuit. 
    -- Needs a type-checker to check that the appended gate has the same size (vertically) to ensure that composing them makes sense, 
    -- and we don't delete/create qubits out of thin air
    | Measure Steps -- Measures the result after applying the gates in steps, and given starting state of |00..00> 
    -- (maybe change this one)


-- From James code:
-- data QOp 
--   = Id Nat -- Identity n: C^{2^n} -> C^{2^n} is the n-qubit identity operator.
--                  -- Identity 0: C^1 -> C^1 scalar multiplication by 1, unit for ⊗. 
--                  -- Identity 1 = I: C^2 -> C^2
--                  -- Identity n is the family of units for ∘.                 
--   | Phase Rational -- Global phase e^{i π θ} (scalar multiplication)
--   | X | Y | Z | H | SX
--   | R QOp Rational  -- Rotation around (possibly multi-qubit) axis defined by QOp by angle (in units of π)
--   | C QOp           -- Controlled (possibly multi-qubit) operator
--   | Permute [Int]                                                                 
--   | Tensor QOp QOp 
--   | DirectSum QOp QOp       
--   | Compose QOp QOp                        
--   | Adjoint QOp 
--   deriving (Show,Eq)