
-- Piping syntax: (H ^ I >> CNOT) [q0, q1], should also be able to take in custum (user-defined) functions that is defined on qubits

-- (^) :: ([Qubit] -> a), ([Qubit] -> a) <-> ([Qubit] -> a)
-- (^) :: (Qubit -> a), (Qubit -> a) <-> ([Qubit] -> a) 
-- (^) takes two functions acting on qubits and merges then into one function that works on a larger list of qubits

-- (>>) :: ([Qubit] -> [Qubit]), ([Qubit] -> a) <-> ([Qubit] -> a)
-- (>>) :: (Qubit -> Qubit), (Qubit -> a) <-> (Qubit -> a) 
-- (>>) Pipes the result of one function into the argument of another function. First function cannot contain measurement

-- Standard library: measure :: Qubit[] -> Bit[] (builtin)
-- meas :: Qubit -> Bit (builtin)
