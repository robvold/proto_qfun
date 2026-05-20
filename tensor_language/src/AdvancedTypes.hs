{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Core types used after parsing/typechecking.
-- You need more code for Vec a n because you still implement the language size checker on the AST, plus conversion/witnesses into Vec
module AdvancedTypes where

import Data.Complex (Complex)

-- | Type-level natural numbers. 
data Nat = Z | S Nat
  deriving (Eq, Show)

-- | Singleton type for type-level natural numbers (Nat).
--
-- A singleton type is a type which has only one value for each possible type index,
-- effectively bridging the gap between the type level and the value level. In this case,
-- 'SNat n' is a singleton for the type-level natural number 'n' (where 'n' has kind 'Nat').
--
-- Why introduce a singleton like SNat?
-- At the type level, Haskell's type checker tracks values like 'n :: Nat', but these do
-- not exist as ordinary runtime values. Using 'SNat n' gives a *runtime value* that encodes
-- which type-level number we are talking about. This lets functions take 'SNat n' as a
-- parameter to reflect type-level information at runtime—making dependent-like patterns possible.
--
-- Why not just use 'Nat'? What extra does 'SNat' provide?
-- The 'Nat' data type is a regular ordinary (value-level) natural number type. It is not
-- indexed: 'Nat' is just 'Z' or 'S n'—there is no connection to any type-level number.
-- 'SNat', however, is indexed by a *type-level* Nat ('n :: Nat'), so 'SNat n' corresponds
-- exactly and only to that type-level number, not just any number. This enables type-safe
-- code that can pattern match on term-level witnesses for known type-level numbers. For
-- example, length-indexed vectors can use ('SNat n') as a way to pass around proofs or
-- manipulate type-indexed quantities at runtime.
--
-- === Constructors:
-- 
-- [@SZ@]  'SZ' is the singleton for zero. It has no arguments, and you can write 'SZ'
--         anywhere a value of type @SNat 'Z'@ is expected.
--
--         Example:
--
--             zeroSNat :: SNat 'Z'
--             zeroSNat = SZ
--
-- [@SS@]  'SS' is the singleton for successor. It takes an 'SNat n' as an argument,
--         and produces an 'SNat ('S n)'. In other words, if you have a singleton 'n'
--         (e.g., @sn@ :: SNat n), then 'SS sn' is a singleton for @'S n@.
--
--         Example:
--
--             oneSNat :: SNat ('S 'Z)
--             oneSNat = SS SZ
--
--             twoSNat :: SNat ('S ('S 'Z))
--             twoSNat = SS (SS SZ)
--
--         You can keep applying 'SS' to build singletons for any natural number.
--
-- === Summary table:
-- 
--  * To construct zero:          SZ                   :: SNat 'Z'
--  * To construct one:           SS SZ               :: SNat ('S 'Z)
--  * To construct two:           SS (SS SZ)          :: SNat ('S ('S 'Z))
--  * To construct n+1:           SS nVal             :: SNat ('S n)
--
-- The leading ' is Haskell notation for “this is a promoted data constructor used in a type,
data SNat (n :: Nat) where
  SZ :: SNat 'Z                    -- ^ Singleton for zero. 'Z is of type Nat, and SNat 'Z is of type SNat 'Z.
  SS :: SNat n -> SNat ('S n)      -- ^ Singleton for successor. 'S is same constructor as S, but used in types to avoid confusion with the S constructor for natural numbers (value level).

-- | 'SNat' can be compared for equality and shown as a string value.
deriving instance Eq (SNat n)
deriving instance Show (SNat n)

-- | Type-level addition for sizes.
-- | Type-level addition for natural numbers (Nats).
--
-- This defines type-level addition -- that is, addition computed at the type level,
-- rather than at run-time on ordinary values. We need this, for example, to reason
-- about the lengths of concatenated vectors, or register sizes, all in the type system.
--
-- === Explanation:
--
-- [@type family ... where ...@]  A 'type family' is a Haskell extension (TypeFamilies)
--                                that allows you to define type-level functions. These
--                                are like ordinary functions, except they compute new
--                                types (not values), based on type inputs.
--                                'type family' declarations come from the TypeFamilies
--                                extension, which is built into modern Haskell (GHC).
--
-- [@(:+)@]                        Here, '(:+)' is the *type* function for addition of 
--                                type-level naturals (our 'Nat'). You can use this to 
--                                compute, for example, 'Vec a (n :+ m)' as the type of
--                                a vector with length equal to the sum of 'n' and 'm'.
--
-- === Rules:
--
-- [@'Z :+ n = n@]                Zero on the left: Adding zero to any number yields that number.
-- 
-- [@'S m :+ n = 'S (m :+ n)@]    If the left is a successor, reduce by recursion:
--                                Add 'm' and 'n', then wrap the result with 'S' (successor).
--
-- === Example usage at the type level:
--
--   * 'Z :+ n'      = n
--   * 'S ('S 'Z) :+ 'S 'Z  = 'S ('S ('S 'Z))   -- (2 + 1 = 3 at type level)
--   * Useful as the length index for concatenated vectors, etc.
--
type family (m :: Nat) :+ (n :: Nat) :: Nat where
  'Z   :+ n = n
  'S m :+ n = 'S (m :+ n)

-- | Set the fixity and precedence for the type-level addition operator (:+).
-- This makes expressions like @a :+ b :+ c@ grouped to the left (left-associative),
-- with a precedence level of 6 (the same as the + operator on regular numbers).
-- This is important for the type checker to know how to group the expressions correctly.
infixl 6 :+

-- | A length-indexed list.
--
-- This is the internal representation of a target-language vector/register.
-- Surface syntax can still be @[Qubit, 2]@ for types and @[q1, q2]@ for
-- values; the parser can keep using ordinary lists until the typechecker
-- constructs a 'Vec'.
-- | A length-indexed vector data type (commonly called "Vec") defined as a GADT.
-- |
-- | - The type 'Vec a n' represents a vector (like a list) of elements of type 'a', 
-- |   where 'n' is a type-level natural number (Nat) representing the length.
-- | - GADT syntax lets us specify the exact type that each constructor returns.
-- |
-- | Constructors:
-- |   - 'VNil' is the empty vector. Its type is 'Vec a 'Z', i.e., a vector of length zero.
-- |   - 'VCons' adds an element 'a' to a vector of length 'n' to get a vector of length 'S n'
-- |     (where 'S n' is the successor of 'n', so the length increases by one).
data Vec a (n :: Nat) where
  VNil  :: Vec a 'Z
  VCons :: a -> Vec a n -> Vec a ('S n) -- Adds an element to the front of the vector, this is the constructor for the vector.
deriving instance Eq a => Eq (Vec a n)
deriving instance Show a => Show (Vec a n)

-- | Alias for quantum/classical registers. The element type determines whether
-- this is a qubit register, bit register, etc.
type Register a n = Vec a n

-- | A single qubit value in the compiler implementation.
--
-- The exact representation can change later; the important part for registers
-- is that qubits are ordinary elements inside a sized vector.
newtype Qubit = Qubit (Complex Double)
  deriving (Eq, Show)

-- | Classical bit values produced by measurement.
newtype Bit = Bit Bool
  deriving (Eq, Show)

-- | A type for finite indices into a vector of length @n@.
-- |
-- | - The type 'Fin n' serves as a compile-time proof that an index is valid for a
-- |   vector of length @n@: any value of type 'Fin n' is guaranteed to be strictly less than @n@.
-- |
-- |   This is achieved by its construction as a GADT with two constructors:
-- |     • 'FZ' (zero) has type 'Fin ('S n)', so it is only available when the length is at least one.
-- |     • 'FS' (successor) takes a value of 'Fin n' and produces a value of 'Fin ('S n)'.
-- |   By induction:
-- |     - There is no way to construct a value of type 'Fin 'Z', so all 'Fin n' must be less than 'n'.
-- |     - Each application of 'FS' yields the next index, always strictly less than the length.
-- | 
-- |   Thus, every inhabitant of 'Fin n' encodes at value and type level the proposition "k < n",
-- |   so GADT pattern matching serves as a proof that no out-of-bounds indices can exist.
-- |
-- | Constructors:
-- |   - 'FZ' is the zero index (the first element). Its type is 'Fin ('S n)', so it is
-- |     a valid index only if the vector/length is at least one.
-- |   - 'FS' takes another finite index 'i' into a vector of length 'n', and
-- |     produces an index into a vector of length 'S n' (one longer).
data Fin (n :: Nat) where
  FZ :: Fin ('S n)                -- Zero index (first value), valid if n >= 1.
  FS :: Fin n -> Fin ('S n)       -- Successor index: shifts index up by one.

deriving instance Eq (Fin n)
deriving instance Show (Fin n)

-- | 'SomeVec' is an existential wrapper around 'Vec'. 
-- | 
-- | == Why not just use 'Vec'?
-- | 'Vec a n' carries its length 'n' at the type level. This is very precise and typesafe,
-- | but in some cases (especially at the program boundary: parser/typechecker, interfacing with runtime metadata, etc.)
-- | we may not know the length at compile time—the length can come from an input (e.g., source text, user data).
-- | 'SomeVec a' allows you to carry around a vector of known-but-abstract length, 
-- | bundling the singleton witness 'SNat n' with the actual vector data 'Vec a n'.
-- |
-- | == Usage
-- | This is used as an implementation/infrastructure type: 
-- | it's particularly useful whenever you create statically typed vectors whose sizes come from 
-- | dynamic (runtime or parsed) data, before GHC can fully resolve the length at the type level.
-- | Example: round-tripping typed vectors across parsing, or interfacing with "dynamically-sized" stuff in a statically safe way.
-- | (Ordinary users will rarely use 'SomeVec' directly; most will use 'Vec'.)
data SomeVec a where
  SomeVec :: SNat n -> Vec a n -> SomeVec a
deriving instance Show a => Show (SomeVec a)

-- | Equality for 'SomeVec' compares the underlying vectors for equality.
-- | This works because 'Vec' is 'Eq' if its element type is 'Eq',
-- | and we can convert 'SomeVec' to a list and compare lists.
instance Eq a => Eq (SomeVec a) where
  SomeVec _ xs == SomeVec _ ys = toList xs == toList ys

-- | 'SomeNat' is an existential wrapper around 'SNat'.
-- | 
-- | === What does "existential" mean here?
-- | An existential type "hides" a type variable, saying "there exists some type, but we won't
-- | tell you what it is." In this case, 'SomeNat' packages up an 'SNat n' value,
-- | but hides the actual type-level 'n'. All you know is: *there exists* an 'n'
-- | such that this 'SomeNat' contains an 'SNat n', but 'n' is not exposed
-- | externally. This is useful for handling values whose type-level information
-- | is not fixed or known at compile time, like when parsing input or interfacing
-- | with runtime data.
-- |
-- | == Why not just use 'SNat'?
-- | 'SNat' carries its value 'n' at the type level. This is very precise and typesafe,
-- | but in some cases (especially at the program boundary: parser/typechecker, interfacing with runtime metadata, etc.)
-- | we may not know the value at compile time—the value can come from an input (e.g., source text, user data).
-- | 'SomeNat' allows you to carry around a singleton for known-but-abstract value, 
-- | bundling the singleton witness 'SNat n' with the actual value 'n'.
data SomeNat where
  SomeNat :: SNat n -> SomeNat
deriving instance Show SomeNat

snatToInteger :: SNat n -> Integer
snatToInteger SZ = 0
snatToInteger (SS n) = 1 + snatToInteger n

-- | Given an 'Integer', attempt to construct a 'SomeNat' (i.e., a runtime witness of some type-level natural number).
-- |
-- | === What is this function useful for?
-- | This function is useful for situations where you obtain a number at runtime (for example, parsed from user input,
-- | file, network, etc.) and you want to *reflect* that value up to the type level, by producing a singleton 'SNat n'
-- | for some 'n', but the specific 'n' is not statically known. By returning 'SomeNat', it "packages" the type-level
-- | 'n' existentially, allowing you to carry a singleton with its hidden type. This enables type-indexed code to
-- | interact safely with dynamically provided sizes/counts/etc.
-- |
-- | === Why not return @Maybe SNat@ or @Maybe Nat@?
-- | - 'Maybe SNat': This would require returning a *concrete* singleton of type 'SNat n', but the type variable 'n'
-- |   must be statically known to the caller. In most dynamic situations, you don't know 'n' at the call site! The
-- |   whole point is that 'n' is only discovered at runtime, hence it must be existentially *hidden* (as in 'SomeNat').
-- |   With only a 'SNat n', type-indexed APIs can't be used without exposing the existential.
-- | - 'Maybe Nat': This represents only a run-time value and loses all connection to singleton witnesses and dependent
-- |   type-level programming. You can't use a 'Nat' to index GADTs or pass it as a proof to APIs expecting 'SNat n'.
-- |   'SNat' bridges the value/type-level gap; 'Nat' is just a datatype.
-- |
-- | Therefore, returning 'SomeNat' allows dynamic-to-static singletons to be packaged up for dependently-typed use,
-- | exactly the intended purpose of singletons/existentials in Haskell.
someNatFromInteger :: Integer -> Maybe SomeNat
someNatFromInteger n
  | n < 0 = Nothing
  | n == 0 = Just (SomeNat SZ)
  | otherwise = do
      SomeNat n' <- someNatFromInteger (n - 1)
      pure (SomeNat (SS n'))

vLength :: Vec a n -> Integer
vLength VNil = 0
vLength (VCons _ xs) = 1 + vLength xs

toList :: Vec a n -> [a]
toList VNil = []
toList (VCons x xs) = x : toList xs

-- | Why does 'fromList' take an explicit 'SNat n' argument instead of just inferring the length from the input [a]?
-- |
-- | In dependently-typed programming patterns in Haskell, especially when working with GADTs like Vec a n (a vector of statically-known length n),
-- | we often want to construct a vector with *exactly* a type-level, compile-time specified length.
-- |
-- | The SNat n serves two closely related purposes:
-- |   1. It acts as a runtime *witness* of the desired length, which is known at the type level (n :: Nat), but not available as a normal value.
-- |   2. It enforces that if and only if the input list *matches* that length, we return a Vec a n. Otherwise, we return Nothing.
-- | This check is essential because, in Haskell, types like Vec a n statically carry the length n. 
-- | If we just tried to produce Vec a n from a list [a] without checking, it might be undefined or unsound if the list is the wrong length.
-- |
-- | Why not just use 'someVecFromList' with existential size (see below)?
-- |   - 'fromList' is precise: You ask for "give me a vector of THIS length n". It is used when you know what length you need at compile-time or from a singleton.
-- |   - someVecFromList is for cases when you *don't* know n at compile-time, and just want "some" vector with n forgotten/existentialized.
-- |
-- | This distinction is critical when implementing type-safe APIs, parsing, and manipulating size-indexed containers.
-- | The explicit SNat n is what allows the typechecker to relate the runtime input, the value-level length, and the type-level n exactly.
fromList :: SNat n -> [a] -> Maybe (Vec a n)
fromList SZ [] = Just VNil
fromList (SS n) (x : xs) = VCons x <$> fromList n xs
fromList _ _ = Nothing

-- | Converts a plain list [a] into a size-indexed vector ('Vec a n'),
-- | existentially packing both the singleton size 'SNat n' and the vector in 'SomeVec a'.
-- |
-- | How does the 'case' work here? Why is it needed, and how is 'n' known?
-- |
-- | When we process (x:xs), we recursively call 'someVecFromList xs'.
-- | This recursive call returns 'SomeVec n xs'', where:
-- |   • 'n' is existentially quantified: it is only "discovered" by recursively
-- |     processing the tail of the list.
-- |   • 'xs'' is the length-indexed vector 'Vec a n' corresponding to the rest of the list.
-- |
-- | The 'case' statement is necessary to unpack the existential quantifier in 'SomeVec n xs'':
-- |   • We don't know what 'n' is _until_ we recurse, so we must pattern match
-- |     to access both the singleton size and the vector tail.
-- |
-- | In the single constructor case for 'SomeVec', this "case" is effectively 
-- | existential unpacking: we _retrieve_ the size witness and the vector value
-- | for the tail, so we can build a value of size one greater.
-- |
-- | Then we construct:
-- |   • a new singleton of size (SS n) (the successor of the tail size)
-- |   • a new vector by prepending 'x' to 'xs''
-- |   • and repackage as 'SomeVec (SS n) (VCons x xs')'
-- |
-- | Even though there is only one constructor for 'SomeVec', the pattern match is
-- | required to "bring n into scope" at the term level. Without it, we cannot
-- | access the existential variable to build the new 'SomeVec'.
someVecFromList :: [a] -> SomeVec a
someVecFromList [] = SomeVec SZ VNil
someVecFromList (x : xs) =
  case someVecFromList xs of -- This is the existential unpacking, we are unpacking the SomeVec n xs' to get the n and xs'. Its not possible to do this without the case statement.
    SomeVec n xs' -> SomeVec (SS n) (VCons x xs')

-- | Indexing into a length-indexed vector.
-- |
-- | For the base case, when the vector is empty ('VNil'), any index 'i :: Fin n' must
-- | be impossible, because there are no values of type 'Fin 0'. That is, 'Fin 'Z'' is uninhabited—
-- | you cannot construct a value of this type! Thus, the pattern match on 'i' in this case
-- | uses "pattern match on an empty set" syntax: 'case i of {}'.
-- | 
-- | The expression 'case i of {}' is only allowed in GADT pattern matches where the type
-- | system knows there are no possible constructors for the type in question. It signals to
-- | the compiler and the reader: "This case is impossible, and there are no constructors of
-- | the required type (here, 'Fin 'Z'')."
-- | 
-- | Why does this work? In Haskell, when 'case x of {}' is written, it means "all alternatives are
-- | impossible" at the given type. The empty case expression is a *proof* of unreachability:
-- |   - There are no possible values for which this branch could be taken,
-- |   - And so it is type-safe to omit a return value.
-- | 
-- | In logic, this matches the principle "from falsehood, anything follows": if you have an input
-- | that cannot exist, you can produce a value of *any* type (here, 'a'). The empty case
-- | is thus a *witness* from an uninhabited type to any type—a proof that this code path
-- | cannot be executed.
vIndex :: Vec a n -> Fin n -> a
vIndex VNil i = case i of {}
vIndex (VCons x _) FZ = x
vIndex (VCons _ xs) (FS i) = vIndex xs i

vMap :: (a -> b) -> Vec a n -> Vec b n
vMap _ VNil = VNil
vMap f (VCons x xs) = VCons (f x) (vMap f xs)

vZipWith :: (a -> b -> c) -> Vec a n -> Vec b n -> Vec c n
vZipWith _ VNil VNil = VNil
vZipWith f (VCons x xs) (VCons y ys) = VCons (f x y) (vZipWith f xs ys)

vAppend :: Vec a m -> Vec a n -> Vec a (m :+ n)
vAppend VNil ys = ys
vAppend (VCons x xs) ys = VCons x (vAppend xs ys)

-- | vSplitAt "peels off" m elements from the front, placing them in the first vector of the output,
-- | and correspondingly shortens the tail; so with each recursive step, the prefix (first list) grows by one element.
vSplitAt :: SNat m -> Vec a (m :+ n) -> (Vec a m, Vec a n)
vSplitAt SZ xs = (VNil, xs)
vSplitAt (SS n) (VCons x xs) =
  let (prefix, suffix) = vSplitAt n xs
   in (VCons x prefix, suffix)
-- The first component of the tuple ('prefix') grows by one element ('x') at each step,
-- so yes, each recursive call increases the size of the first list in the tuple by one.