-- | Abstract syntax for the tensor / reversible surface language (see
-- @example_programs/*.tl@). 
module AST (
  Identifier,
  Program (..),
  Decl (..),
  FunClause (..),
  FunctionTypeExpression (..),
  TypeExpr (..),
  LeftExpr (..),
  Expr (..),
  Pattern (..),
  PrimType (..),
  listExpr,
  listLeftExpr,
  listPattern,
  tupleExpr,
  tupleLeftExpr,
  tuplePattern,
) where

-- | Surface identifiers (@main@, @q0@, @H@, etc.).
type Identifier = String

-- | A program is a sequence of declarations
newtype Program = Program {programDecls :: [Decl]}
  deriving (Eq, Show)

-- | A declaration is a function definition
data Decl = Decl
  { declIdentifier :: Identifier
  , declType :: FunctionTypeExpression
  , declClauses :: [FunClause]
  }
  deriving (Eq, Show)

-- | One equation: formal parameter pattern and right-hand side.
data FunClause = FunClause
  { clauseParams :: Pattern
  , clauseRhs :: Expr
  }
  deriving (Eq, Show)

data FunctionTypeExpression
  = TNonReversibleFunctionNoArg TypeExpr -- nullary non-reversible decl, e.g. @main :: Program@ or @f :: (Bit, Qubit)@
  | TNonReversibleFunction TypeExpr TypeExpr
  | TReversibleFunction TypeExpr TypeExpr
  deriving (Eq, Show)

data PrimType = TProgram | TNat | TBit | TQubit
  deriving (Eq, Show)

data TypeExpr
  = TPrim PrimType  
  | TVec TypeExpr Integer
  | TPolymorphicVec TypeExpr
  | TTuple [TypeExpr] -- Tuple type constructor, e.g. (Int, Int)
  -- | TParen TypeExpr -- Change to FunctionTypeExpression? -- Add if higher order functions are added.
  -- | TConstructor Identifier -- Constructor type constructor, only usefull for programmer specified types.
  deriving  (Eq, Show)

-- | Patterns: a single @LeftExpr@, or @PNoArg@ for nullary clauses (@main = …@).
data Pattern
  = PLeftExpr LeftExpr
  | PNoArg -- pattern matching on a no-argument function, e.g. main = ...
  deriving (Eq, Show)

data LeftExpr
  = PName Identifier -- Variable name (x), or nullary function or constructor (Zero) application.
  | PCons LeftExpr LeftExpr -- list cons (x:xs)
  | PNil -- empty list []
  | PTuple [LeftExpr] -- tuple, e.g. (b0, b1)
  | PLitUnresolved Integer -- unresolved numeric literal (Nat or Bit)
  | PApply Identifier LeftExpr -- Function or constructor application, e.g. @CNOT [q1, q2]@ or @Succ Zero@
-- | PParen a -- parenthesized expression (e.g. nested expressions or patterns) 
  deriving (Eq, Show)


-- | Surface expressions
data Expr
  = ELet [(LeftExpr, Expr)] Expr
  | ECase Expr [(LeftExpr, Expr)] -- case arm patterns are patterns (usually @PLeftExpr@)
  | ELeftExpr (LeftExpr) -- variables, literals, lists, tuples
  deriving (Eq, Show)

-- | Build a list left-expression from elements ([a, b] desugaring).
listLeftExpr :: [LeftExpr] -> LeftExpr
listLeftExpr = foldr PCons PNil

-- | Build a list expression from elements ([a, b] desugaring).
listExpr :: [LeftExpr] -> Expr
listExpr = ELeftExpr . listLeftExpr

-- | Build a tuple left-expression from elements ((a, b) desugaring).
tupleLeftExpr :: [LeftExpr] -> LeftExpr
tupleLeftExpr = PTuple

-- | Build a tuple expression from elements ((a, b) desugaring).
tupleExpr :: [LeftExpr] -> Expr
tupleExpr = ELeftExpr . tupleLeftExpr

-- | Build a list pattern from elements ([x, y] desugaring).
listPattern :: [LeftExpr] -> Pattern
listPattern = PLeftExpr . listLeftExpr

-- | Build a tuple pattern from elements ((x, y) desugaring).
tuplePattern :: [LeftExpr] -> Pattern
tuplePattern = PLeftExpr . tupleLeftExpr



-- Maybe add in the future to the language:
-- Sequenzing and tensoring of functions/operators/gates
-- Shorthand syntax/type signature for polymorphic sized arrays ([a, n] -> [a])
-- Polymorphic type signature for functions
-- Ancilla type signature for the types: Int, An (Int -> Int) <-> Int, here is (Int -> Int) kept static over the course of the computation
-- guards on case expressions
-- Possibilty to add sum types
-- Possible other changes to the language from RFun
-- Maybe add a position for identifiers
-- Gates and standard data types will be added lower in compilation chain in a IR-AST
-- Change the definition of quantum data to a recursive type Qdata = Qubit (some value) | Qubit ... Qdata
