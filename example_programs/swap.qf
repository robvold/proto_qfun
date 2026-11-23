main :: Bit[2]
main =
  let [q1, q2] = qinit 2
      q1' = X q1
      (a, b) = swap (q1', q2)
  in measure [a, b]

swap :: (Qubit, Qubit) <-> (Qubit, Qubit)
swap (q1, q2) = (q2, q1)
