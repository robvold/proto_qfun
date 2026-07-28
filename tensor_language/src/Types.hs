module Types(Qubit, Bit(..), Nat(..)) where

import Data.Complex (Complex)

data Qubit = Qubit (Complex Double)
  deriving (Eq, Show)

data Bit = Bit Bool
  deriving (Eq, Show)

-- Natural numbers, should maybe replace ints/numbers. 
data Nat = Z | S Nat
  deriving (Eq, Show)

-- Possibly implement a type for a quantum register that functions work with instead of working with qubits and bits