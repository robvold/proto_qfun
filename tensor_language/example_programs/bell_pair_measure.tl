main :: Program
main = bellPairMeasure

-- Cannot be reversed
bellPairMeasure :: Unrev [bit]
bellPairMeasure = 
  let [q0, q1] = qinit 2
      q0' = H q0
      q' = CNOT [q0', q1]
  in measure q'

