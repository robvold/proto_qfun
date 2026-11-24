module Types (
  Bit (..),
) where

import Data.Complex (Complex)

-- | Qubit is a opaque type that represents a qubit.
data Qubit = Qubit (Complex Double)
  deriving (Eq, Show)

data Bit = Bit Bool
  deriving (Eq, Show)

-- -- | Natural numbers. 
-- data Nat = Zero | Succ Nat
--   deriving (Eq, Show)

-- intToNat :: Integer -> Nat
-- intToNat 0 = Zero
-- intToNat n = Succ (intToNat (n - 1))

-- natToInteger :: Nat -> Integer
-- natToInteger Zero = 0
-- natToInteger (Succ n) = 1 + natToInteger n

-- natToInt :: Nat -> Int
-- natToInt Zero = 0
-- natToInt (Succ n) = 1 + natToInt n

-- Possibly implement a type for a quantum register that functions work with instead of working with qubits and bits
