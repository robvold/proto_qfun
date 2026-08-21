main :: Program
main = measurementFeedForward

-- Returns two equal bits
measurementFeedForward :: Bit[2]
measurementFeedForward =
  let [q0, q1] = qinit 2 
      q0' = H q0
      b = meas q0'
  in case b of
        0 -> [0, meas (I q1)]
        1 -> [1, meas (X q1)]


