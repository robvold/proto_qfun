main :: Qubit[4]
main =
  let [q0, q1, q2, q3] = qinit 4
  in onFirstTwo (q0, q1, [q2, q3])

-- Split off two qubits, then put them back on the front of the tail.
onFirstTwo :: (Qubit, Qubit, Qubit[2]) <-> Qubit[4]
onFirstTwo (q0, q1, qs) =
  let out = q0 : q1 : qs in out
