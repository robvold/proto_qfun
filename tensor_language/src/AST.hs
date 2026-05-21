-- | Abstract syntax for the tensor / reversible surface language (see
-- @example_programs/*.tl@). 
module AST (
  Identifier,
  Program (..),
  Decl (..),
  FunClause (..),
  TypeExpr (..),
  Expr (..),
  Pattern (..),
  listExpr,
  listPattern,
) where

-- | Surface identifiers (@main@, @q0@, @H@, etc.).
type Identifier = String
type PolymorphicVar = String

-- | A program is a sequence of declarations
newtype Program = Program {programDecls :: [Decl]}
  deriving (Eq, Show)

-- | A declaration is a function definition
data Decl = Decl
  { declIdentifier :: Identifier
  , declType :: TypeExpr
  , declClauses :: [FunClause]
  }
  deriving (Eq, Show)

-- | One equation: formal parameters (patterns) and right-hand side.
data FunClause = FunClause
  { clauseParams :: [Pattern]
  , clauseRhs :: Expr
  }
  deriving (Eq, Show)

data TypeExpr
  = TConstructor Identifier
  | TNonReversibleFunction TypeExpr TypeExpr
  | TReversibleFunction TypeExpr TypeExpr
  | TVec TypeExpr Integer
  | TPolymorphicVec TypeExpr PolymorphicVar -- Polymorphic sized vector type constructor
  | TMultiArg [TypeExpr] -- Multi-argument type constructor, e.g. Int,Int
  | TParen TypeExpr 
  | TEmptyType -- Empty type constructor, e.g. ()
  deriving  (Eq, Show)

-- | Patterns use a single cons / nil representation; [x, y] is parser sugar.
data Pattern
  = PVar Identifier -- pattern matching on a variable (x)
  | PCons Pattern Pattern -- pattern matching on a list (x:xs) cons stands for construct
  | PNil -- pattern matching on an empty list []
  | PInteger Integer -- pattern matching on an integer
  deriving (Eq, Show)


-- | Surface expressions
-- Lists are ECons / ENil only; [a, b] is parser sugar.
data Expr
  = EVar Identifier
  | ELit Integer
  | EApp Identifier [Expr] -- Function application, e.g. CNOT [q1, q2]. Must look loke this due to this sytax "(H >> H) [q1]", (..) is not an identifier
  | ELet [(Pattern, Expr)] Expr -- @let@ binding group; expression after "in"
  | ECase Expr [(Pattern, Expr)] -- Case expression
  | ECons Expr Expr -- Expression representing the cons of two expressions (x:xs)
  | ENil -- Expression representing the empty list []
  | EParen Expr
  deriving (Eq, Show)

-- | Build a list expression from elements ([a, b] desugaring).
listExpr :: [Expr] -> Expr
listExpr = foldr ECons ENil

-- | Build a list pattern from elements ([x, y] desugaring).
listPattern :: [Pattern] -> Pattern
listPattern = foldr PCons PNil



-- Maybe add in the future to the language:
-- Sequenzing and tensoring of functions/operators/gates
-- Shorthand syntax/type signature for polymorphic sized arrays ([a, n] -> [a])
-- Unrev a shorthand in type signature for the type () -> a
-- Polymorphic type signature for functions
-- Ancilla type signature for the types: Int, An (Int -> Int) <-> Int, here is (Int -> Int) kept static over the course of the computation
-- guards on case expressions
-- Possibilty to add sum and product types
-- Tupples in the language
-- Possible other changes to the language from RFun
-- Maybe add a position for identifiers
-- Gates and standard data types will be added lower in compilation chain in a IR-AST
-- Change the definition of quantum data to a recursive type Qdata = Qubit (some value) | Qubit ... Qdata