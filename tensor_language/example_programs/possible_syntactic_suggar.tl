
-- Piping syntax: (H ^ I >> CNOT) [q0, q1], should also be able to take in custum (user-defined) functions that is defined on qubits

-- (^) :: ([Qubit] -> a), ([Qubit] -> a) <-> ([Qubit] -> a)
-- (^) :: (Qubit -> a), (Qubit -> a) <-> ([Qubit] -> a) 
-- (^) takes two functions acting on qubits and merges then into one function that works on a larger list of qubits

-- (>>) :: ([Qubit] -> [Qubit]), ([Qubit] -> a) <-> ([Qubit] -> a)
-- (>>) :: (Qubit -> Qubit), (Qubit -> a) <-> (Qubit -> a) 
-- (>>) Pipes the result of one function into the argument of another function. First function cannot contain measurement

-- Unrev [Bit, 2] is equal to () -> [Bit, 2]

-- Standard library function to measure a list of qubits
-- meas is a function that measures one qubit
measure :: [Qubit, n] -> [Bit, n]
measure (x:xs) = (meas x : measure xs)
measure [] = []

-- Inbuilt function in the language
-- meas :: Qubit -> Bit
