main :: (Bit[2], Qubit)
main = quantumTeleport

-- Quantum teleportation: transfer |ψ⟩ on q0 (Alice) to q2 (Bob) using a shared
-- Bell pair on q1 (Alice) and q2 (Bob). Two classical bits (b0, b1) tell Bob
-- which correction to apply: X^b1 Z^b0 on his qubit.
--
-- q0: state to teleport  ;  q1, q2: Bell-pair halves (start as |0⟩|0⟩)
quantumTeleport :: (Bit[2], Qubit)
quantumTeleport =
  let [q0, q1, q2] = qinit 3
      [q0', q1', q2'] = teleportSetup [q0, q1, q2]
      [b0, b1] = measure [q0', q1']
  in case b0 of
       0 -> (case b1 of
               0 -> ([0, 0], (I q2'))
               1 -> ([0, 1], (X q2'))
            )
       1 -> (case b1 of
               0 -> ([1, 0], (Z q2'))
               1 -> ([1, 1], (X (Z q2')))
            )

-- Would not work in current implementation
-- quantumTeleportNotWorking :: (Bit[2], Qubit)
-- quantumTeleportNotWorking =
--   let [q0, q1, q2] = qinit 3
--       [q0', q1', q2'] = teleportSetup [q0, q1, q2]
--       [b0, b1] = measure [q0', q1']
--   in case b0 of
--        0 -> ([0, 1], (X q2')) -- drops b1 here
--        1 -> (case b1 of
--                0 -> ([1, 0], (Z q2'))
--                1 -> ([1, 1], (X (Z q2')))
--             )

quantumTeleport2 :: (Bit[2], Qubit)
quantumTeleport2 =
  let [q0, q1, q2] = qinit 3
      [q0', q1', q2'] = teleportSetup [q0, q1, q2]
      [b0, b1] = measure [q0', q1']
  in case [b0, b1] of
       [0, 0] -> ([0, 0], (I q2'))
       [0, 1] -> ([0, 1], (X q2'))
       [1, 0] -> ([1, 0], (Z q2'))
       [1, 1] -> ([1, 1], (X (Z q2')))

-- Bell pair on q1, q2, then Alice entangles q0 with q1 and applies H on q0
teleportSetup :: Qubit[3] <-> Qubit[3]
teleportSetup [q0, q1, q2] =
  let [q1', q2'] = createBellPair [q1, q2]
      [q0', q1''] = alicePreMeasure [q0, q1']
  in [q0', q1'', q2']

createBellPair :: Qubit[2] <-> Qubit[2]
createBellPair [q1, q2] =
  let q1' = H q1 in CNOT [q1', q2]

-- Alice: CNOT(q0, q1) then H(q0) before measuring both qubits
alicePreMeasure :: Qubit[2] <-> Qubit[2]
alicePreMeasure [q0, q1] =
  let [q0', q1'] = CNOT [q0, q1]
      q0'' = H q0'
  in [q0'', q1']
