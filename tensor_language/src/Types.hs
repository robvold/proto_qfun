module Types(Qubit, Bit) where

import Data.Complex (Complex)

data Qubit = Qubit (Complex Double)
  deriving (Eq, Show)

data Bit = Bit Bool
  deriving (Eq, Show)

-- Possibly implement a type for a quantum register that functions work with instead of working with qubits and bits