module Types(Qubit, Bit(..), Nat(..)) where

import Data.Complex (Complex)

-- | Qubit is a opaque type that represents a qubit.
data Qubit = Qubit (Complex Double)
  deriving (Eq, Show)

data Bit = Bit Bool
  deriving (Eq, Show)

-- | Natural numbers. 
data Nat = Zero | Succ Nat
  deriving (Eq, Show)

-- Possibly implement a type for a quantum register that functions work with instead of working with qubits and bits