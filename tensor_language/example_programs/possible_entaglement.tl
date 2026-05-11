-- You can only create or delete qubits/bits in a function with Program type: Does this make sense? 
-- Maybe not
main :: Program -- Program might be a type synonym for unrev 
main = createGHZ (qinit 2)

-- Relies on the input being only 0
-- Maybe have some sort of type-checking for this. Possibly dependent types
-- Size of array must be 2
createGHZ :: [Qubit, 2] <-> [Qubit, 2]
createGHZ [q0, q1] = (H ^ I >> CNOT) [q0, q1] -- Piping syntax, should also be able to take in custum (user-defined) functions that is defined on qubits
