main :: Program
main = bellPairMeasure

-- Cannot be reversed
-- Unrev [Bit, 2] is equal to () -> [Bit, 2]
bellPairMeasure :: Unrev [Bit, 2]
bellPairMeasure = 
  let [q0, q1] = qinit 2
      q0' = H q0
      q' = CNOT [q0', q1]
  in measure q'

-- Standard library function to measure a list of qubits
-- meas is a function that measures one qubit
measure :: [Qubit] -> [Bit]
measure (x:xs) = (meas x : measure xs)
measure [x] = [meas x]
measure [] = []

-- Inbuilt function in the language
-- meas :: Qubit -> Bit


