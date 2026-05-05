module AST (Circuit(..), Primitive(..), Gate(..), Program(..), GateName) where

type Qubit = Integer
type GateName = String

data Primitive
  = I Qubit
  | X Qubit
  | Y Qubit
  | Z Qubit
  | H Qubit
  | CNOT Qubit Qubit
  deriving (Eq, Show)

data Gate
  = Prim Primitive
  | Call GateName [Qubit]   -- name and actual qubit arguments
  deriving (Eq, Show)

data Circuit = Circuit
  { numQubits :: Integer
  , gates     :: [Gate]
  } deriving (Eq, Show)

-- A whole program: a list of named circuits
data Program = Program
  { definitions :: [(String, Circuit)]   -- name -> circuit
  } deriving (Eq, Show)




-------------------------------------
-- Potential AST after type-checking:
-------------------------------------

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