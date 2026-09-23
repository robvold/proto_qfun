main :: Program
main = toffoliMeasure

-- |110⟩ then Toffoli flips the target -> |111⟩
toffoliMeasure :: Bit[3]
toffoliMeasure =
  let [q0, q1, q2] = qinit 3
      q0' = X q0
      q1' = X q1
      qs = toffoli [q0', q1', q2]
  in measure qs
