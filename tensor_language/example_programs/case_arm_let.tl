main :: (Bit, Qubit[2])
main = caseArmLets

-- Measure q0, then each arm uses the remaining pair: list-let CNOT, or a
-- user-defined gate function.
caseArmLets :: (Bit, Qubit[2])
caseArmLets =
  let [q0, q1, q2] = qinit 3
      q0' = H q0
      b = meas q0'
  in case b of
       0 ->
         let [q1', q2'] = CNOT [q1, q2]
         in (0, [q1', q2'])
       1 ->
         let [q1', q2'] = applyXFirst [q1, q2]
         in (1, [q1', q2'])

applyXFirst :: Qubit[2] <-> Qubit[2]
applyXFirst [q1, q2] =
  let q1' = X q1 in [q1', q2]
