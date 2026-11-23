
-- Piping syntax: (H ^ I >> CNOT) [q0, q1], should also be able to take in custum (user-defined) functions that is defined on qubits

-- (^) :: (Qubit[n] -> a), (Qubit[m] -> a) -> (Qubit[n+m] -> a)
-- (^) :: (Qubit -> a), (Qubit -> a) <-> (Qubit[2] -> a) 
-- (^) takes two functions acting on qubits and merges then into one function that works on a larger list of qubits

-- (>>) :: (Qubit[n] <-> Qubit[n]), (Qubit[n] -> a) <-> (Qubit[n] -> a)
-- (>>) :: (Qubit <-> Qubit), (Qubit -> a) <-> (Qubit -> a) 
-- (>>) Pipes the result of one function into the argument of another function. First function cannot contain measurement

-- Standard library: measure :: Qubit[n] -> Bit[n] (builtin, n is the length of the argument)
-- qinit :: Nat -> Qubit[n] (builtin, n is the closed Nat argument)
-- meas :: Qubit -> Bit (builtin)
