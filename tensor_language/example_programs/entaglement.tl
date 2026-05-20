main :: Program
main = createGHZ (qinit 2)

-- Relies on the input being only 0, this can be solved using guards, with a error state being the other option
-- Maybe have some sort of type-checking for this. Possibly dependent types
-- Size of array must be 2
createGHZ :: [Qubit, 2] <-> [Qubit, 2]
createGHZ [q0, q1] = 
    let q0' = H q0 in CNOT [q0', q1]

