main :: Program -- Program might be a type synonym for Unrev a
main = createGHZ (qinit 2)

-- Relies on the input being only 0, this can be solved using guards, with a error state being the other option
-- Maybe have some sort of type-checking for this. Possibly dependent types
-- Size of array must be 2
createGHZ :: [Qubit, 2] <-> [Qubit, 2]
createGHZ [q0, q1] = (H ^ I >> CNOT) [q0, q1] -- Piping syntax, should also be able to take in custum (user-defined) functions that is defined on qubits

-- (^) :: ([Qubit] -> a), ([Qubit] -> a) <-> ([Qubit] -> a)
-- (^) :: (Qubit -> a), (Qubit -> a) <-> ([Qubit] -> a) 
-- (^) takes two functions acting on qubits and merges then into one function that works on a larger list of qubits

-- (>>) :: ([Qubit] -> [Qubit]), ([Qubit] -> a) <-> ([Qubit] -> a)
-- (>>) :: (Qubit -> Qubit), (Qubit -> a) <-> (Qubit -> a) 
-- (>>) Pipes the result of one function into the argument of another function. First function cannot contain measurement
