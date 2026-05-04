module AST (Circuit(..), Primitive(..), Gate(..), Program(..), GateName) where

type Qubit = Integer
type GateName = String

-- Primitive gates (fixed names)
data Primitive
  = I Qubit
  | X Qubit
  | Y Qubit
  | Z Qubit
  | H Qubit
  | CNOT Qubit Qubit
  deriving (Eq, Show)

-- A gate can be a primitive or a call to a named subcircuit
data Gate
  = Prim Primitive
  | Call GateName [Qubit]   -- name and actual qubit arguments
  deriving (Eq, Show)

-- A circuit definition (named or unnamed)
data Circuit = Circuit
  { numQubits :: Integer
  , gates     :: [Gate]
  } deriving (Eq, Show)

-- A whole program: a list of named circuits (order matters)
-- The first circuit could be the main one, or you can have a separate "entry point".
data Program = Program
  { definitions :: [(String, Circuit)]   -- name -> circuit
  } deriving (Eq, Show)



------------------------------------------------------------------
-- type Qubit = Integer

-- -- Primitive gates with their qubit arguments
-- data Primitive
--   = I Qubit
--   | X Qubit
--   | Y Qubit
--   | Z Qubit
--   | H Qubit
--   | CNOT Qubit Qubit
--   deriving (Eq, Show)

-- -- A gate is either a primitive or a whole circuit used as a composite gate
-- data Gate
--   = Prim Primitive
--   | Inline Circuit        -- embed a circuit as a "sub‑gate"
--   deriving (Eq, Show)

-- -- A circuit has a fixed number of qubits and a sequence of gates
-- data Circuit = Circuit
--   { numQubits :: Integer
--   , gates     :: [Gate]
--   } deriving (Eq, Show)

-- data Exp = 
--     Circuit Circuit --Nat er ant qubits i kretsen og circuit er selve circuiten
--     deriving (Eq, Show)
--------------------------------------------------------------------------

-- import Data.Complex
-- import Data.Matrix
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


-- type Nat = Integer -- Vurder om dette skal forandres til Natural package, eventuelt smart constructor?

-- data Exp = 
--     Circuit Nat Circuit --Nat er ant qubits i kretsen og circuit er selve circuiten
--     deriving (Eq, Show)

-- -- potensielt ha en variabel til Circuit som er et tall og skjekk at dette tallet ikke blir overskridet av tensor?
-- -- Trenger kanskje ikke å være en egen variabel til typen, kan være noe som blir sjekket i tensor bare. 
-- data Circuit
--     = I Nat | X Nat | Y Nat | Z Nat | H Nat
--     | Tensor Circuit Circuit
--     | Composition Circuit Circuit -- Should check if we have the same size of the circuits
--     deriving (Eq, Show)
    -- Legg til nummer som sier hvilken posisjon den har i sin circuit??
    -- | SX --Potetially add other single qubit gates like arbritrary rotation, or adjoint of another gate



-- Potetial different way of doing the AST, with less modularity, but potetially more safety. 
-- data SingleQubitGate
--    = X | Y | Z | H | SX

-- data MultiQubitGate
--     = Ctrl MultiQubitGate
--     | Tensor SingleQubitGate MultiQubitGate
--     | SQG SingleQubitGate -- Single Qubit Gate so you can directly get 

-- data QubitGates
--     = Composition QubitGates MultiQubitGate -- Appends a gate to the end of the current circuit. 
--     -- Needs a type-checker to check that the appended gate has the same size (vertically) to ensure that composing them makes sense, 
--     -- and we don't delete/create qubits out of thin air

-- data Circuit
--     = PureCircuit QubitGates
--     -- | Measure QubitGates -- Measures the result after applying the gates in steps, and given starting state of |00..00> 
--     -- (maybe change this one)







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