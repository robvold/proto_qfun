main :: Program (bit, bit)
main = measurementFeedForward

measurementFeedForward :: Unrev (bit, bit)
measurementFeedForward =
  let [q0, q1] = qinit 2 
      q0' = H q0
      b = measure q0'
  in case b of
        0 -> (0, measure (I q1))
        1 -> (1, measure (X q1))


