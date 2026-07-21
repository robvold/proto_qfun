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

data TypeExpr
  = TConstructor Identifier -- Constructor type constructor, e.g. Int, Bit, Qubit, etc.
  | TVec TypeExpr Integer
  | TPolymorphicVec TypeExpr
  | TTuple [TypeExpr] -- Tuple type constructor, e.g. (Int, Int)
  | TParen TypeExpr -- Change to FunctionTypeExpression?
  | TEmptyType -- Empty type constructor, e.g. ()
  deriving  (Eq, Show)

-- | Patterns: a single @LeftExpr@, or @PNoArg@ for nullary clauses (@main = …@).
data Pattern
  = PLeftExpr (LeftExpr Pattern)
  | PNoArg -- pattern matching on a no-argument function, e.g. main = ...
  deriving (Eq, Show)

-- I must potentially add a NoArg used function application without any arguments. 
data LeftExpr a
  = PVar Identifier -- pattern matching on a variable (x) Maybe change this to PVarOrEAppNoArg, then let the TC fix it to the correct one.
  | PLit Integer -- integer literal in a left expression
  | PCons  (LeftExpr a) (LeftExpr a) -- list cons (x:xs)
  | PNil -- empty list []
  | PInteger Integer -- pattern matching on an integer, e.g. @case@ arm @0@
  | PEmptyType -- empty type constructor, e.g. ()
  | PTuple [a] -- tuple, e.g. (b0, b1)
  | PParen a -- parenthesized expression (e.g. nested expressions or patterns) 
  deriving (Eq, Show)

-- | Surface expressions
data Expr
  = EApp Identifier (LeftExpr Expr) -- Function application, e.g. @CNOT [q1, q2]@ or @I q2'@
  | EAppNoArg Identifier             -- quantumTeleport
  | ELet [(Pattern, Expr)] Expr
  | ECase Expr [(Pattern, Expr)] -- case arm patterns are patterns (usually @PLeftExpr@)
  | ELeftExpr (LeftExpr Expr) -- variables, literals, lists, tuples
  deriving (Eq, Show)

-- | Build a list left-expression from elements ([a, b] desugaring).
listLeftExpr :: [LeftExpr a] -> LeftExpr a
listLeftExpr = foldr PCons PNil

-- | Build a list expression from elements ([a, b] desugaring).
listExpr :: [LeftExpr Expr] -> Expr
listExpr = ELeftExpr . listLeftExpr

-- | Build a tuple left-expression from elements ((a, b) desugaring).
tupleLeftExpr :: [a] -> LeftExpr a
tupleLeftExpr = PTuple

-- | Build a tuple expression from elements ((a, b) desugaring).
tupleExpr :: [Expr] -> Expr
tupleExpr = ELeftExpr . tupleLeftExpr

-- | Build a list pattern from elements ([x, y] desugaring).
listPattern :: [LeftExpr Pattern] -> Pattern
listPattern = PLeftExpr . listLeftExpr

-- | Build a tuple pattern from elements ((x, y) desugaring).
tuplePattern :: [Pattern] -> Pattern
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
