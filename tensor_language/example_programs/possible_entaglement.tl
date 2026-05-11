-- You can only create or delete qubits/bits in a function with Program type: Does this make sense? 
-- Maybe not
main :: Program -- Program might be a type synonym for unrev 
main = createGHZ (qinit 2)

-- Relies on the input being only 0
-- Maybe have some sort of type-checking for this. Possibly dependent types
createGHZ :: [qubit] <-> [qubit]
createGHZ [q1, q2] = (H ^ I >> CNOT) [q0, q1]
