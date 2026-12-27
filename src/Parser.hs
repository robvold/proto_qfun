module Parser (parseProtoQfun) where

import AST
  ( Decl (..),
    Expr (..),
    FunClause (..),
    FunctionTypeExpression (..),
    Identifier,
    LeftExpr (..),
    Pattern (..),
    PrimType (..),
    Program (..),
    TypeExpr (..),
    Callee (..),
    listLeftExpr,
    tupleLeftExpr,
  )
import Control.Applicative ((<|>), empty)
import Control.Monad (void, when)
import Control.Monad.Combinators.Expr (Operator (..), makeExprParser)
import Data.Char (isAlpha, isAlphaNum)
import Data.Void (Void)
import Text.Megaparsec
  ( Parsec,
    between,
    choice,
    chunk,
    eof,
    errorBundlePretty,
    lookAhead,
    many,
    notFollowedBy,
    parse,
    satisfy,
    some,
    try,
  )
import Text.Megaparsec.Char (spaceChar)
import Text.Megaparsec.Char.Lexer (decimal, skipLineComment, space)

type Parser = Parsec Void String

horizontalSpace :: Parser ()
horizontalSpace = void $ many (satisfy (\c -> c == ' ' || c == '\t'))

-- | Skip whitespace and line comments 
spaceOrLineComment :: Parser ()
spaceOrLineComment = space (void spaceChar) (skipLineComment "--") empty

lexeme :: Parser a -> Parser a
lexeme p = p <* horizontalSpace


-- Natural-number size in @qinit n@ and @Type[n]@.
lDecimal :: Parser Integer
lDecimal = lexeme decimal

keywords :: [String]
keywords =
  [ "let",
    "in",
    "case",
    "of",
    "qinit",
    "uncall",
    "ctrl",
    "lift"
  ]

possibleIdentifierChar :: Parser Char
possibleIdentifierChar = satisfy (\c -> isAlphaNum c || c == '_' || c == '\'')

lIdentifier :: Parser Identifier
lIdentifier = lexeme $ try $ do
  c <- satisfy isAlpha
  cs <- many possibleIdentifierChar
  let name = c : cs
  if name `elem` keywords
    then fail $ "reserved keyword used as name: " ++ name
    else return name

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy possibleIdentifierChar

lSymbol :: String -> Parser ()
lSymbol s = lexeme $ void $ try (chunk s)

-- | Parse @p@ between @(@ and @)@; newlines/comments allowed before @)@.
parens :: Parser a -> Parser a
parens = between (lSymbol "(") (spaceOrLineComment *> lSymbol ")")

-- | Parse @p@ between @[@ and @]@; newlines/comments allowed before @]@.
brackets :: Parser a -> Parser a
brackets = between (lSymbol "[") (spaceOrLineComment *> lSymbol "]")

-- | Single colon for list cons / pattern cons, not part of @::@.
lColonCons :: Parser ()
lColonCons = lexeme $ lSymbol ":" <* notFollowedBy (satisfy (== ':'))

-- ---------------------------------------------------------------------------
-- Types
--
-- Declaration types: bare type, @->@, or @<->@ with a single type, or nested tuple or lists on
-- each side. Parentheses around a single type are stripped

pFunctionTypeExpr :: Parser FunctionTypeExpression
pFunctionTypeExpr = do
  lhs <- pTypeExpr
  choice
    [ TNonReversibleFunction lhs <$> (lSymbol "->" *> pTypeExpr),
      TReversibleFunction lhs <$> (lSymbol "<->" *> pTypeExpr),
      pure $ TNonReversibleFunctionNoArg lhs
    ]


pTypeExpr :: Parser TypeExpr
pTypeExpr = do
  t <- pTypeParens <|> pTypeAtomSimple
  sizes <- many (brackets lDecimal)
  pure (foldl TVec t sizes)

pTypeParens :: Parser TypeExpr
pTypeParens =
  try $
    parens $ do
      t <- pTypeExpr
      rest <- many (try (lSymbol "," *> pTypeExpr))
      case rest of
        [] -> pure t
        _ -> pure (TTuple (t : rest))

pTypeAtomSimple :: Parser TypeExpr
pTypeAtomSimple = do
  name <- lIdentifier
  case name of
    "Bit" -> pure (TPrim TBit)
    "Qubit" -> pure (TPrim TQubit)
    _ -> fail $ "unknown type: " ++ name

-- ---------------------------------------------------------------------------
-- Left-expressions
--
-- Bracket lists [q0, q1] and cons x:xs desugar to the same AST
-- Juxtaposition is always @PApply@

-- | A let pattern. Same forms as a left-expression, except a bit literal.
pLetPattern :: Parser LeftExpr
pLetPattern = pLeftExpr' False

pLeftExpr :: Parser LeftExpr
pLeftExpr = pLeftExpr' True

pLeftExpr' :: Bool -> Parser LeftExpr
pLeftExpr' bits = makeExprParser (pLeftAtom bits) [[InfixR (PCons <$ lColonCons)]]


pLeftAtom :: Bool -> Parser LeftExpr
pLeftAtom includeBit =
  choice
    [ pLeftList includeBit,
      pBitLit includeBit,
      pQinit,
      try (pLeftApply includeBit),
      PName <$> lIdentifier,
      pLeftParens includeBit
    ]

pLeftList :: Bool -> Parser LeftExpr
pLeftList includeBit  =
  brackets $
    choice
      [ try $ do
          e <- pLeftExpr' includeBit
          rest <- many (lSymbol "," *> pLeftExpr' includeBit)
          pure $ listLeftExpr (e : rest),
        pure PNil
      ]

pBitLit :: Bool -> Parser LeftExpr
pBitLit shouldParseBit
  | shouldParseBit = do
      n <- try lDecimal
      if n == 0 || n == 1
        then pure (PBitLit n)
        else fail "numbers are only allowed as the qinit size"
  | otherwise = do
      _ <- pBitLit True
      fail "bit literal is not allowed in a let pattern"

pQinit :: Parser LeftExpr
pQinit = PQinit <$> (lKeyword "qinit" *> try lDecimal)


pCallee :: Parser Callee
pCallee =
  choice
    [ CUncall <$> (lKeyword "uncall" *> lIdentifier)
    , CCtrl <$> (lKeyword "ctrl" *> lIdentifier)
    , CLift <$> (lKeyword "lift" *> lIdentifier)
    , CName <$> lIdentifier
    ]

pLeftApply :: Bool -> Parser LeftExpr
pLeftApply includeBit = do
  callee <- pCallee
  horizontalSpace
  arg <- pLeftAppArg includeBit
  pure (PApply callee arg)

pLeftAppArg :: Bool -> Parser LeftExpr
pLeftAppArg includeBit =
  choice
    [ pLeftList includeBit,
      pBitLit includeBit,
      pQinit,
      PName <$> lIdentifier,
      pLeftParens includeBit
    ]

-- | Parentheses: grouping stripped, or tuple @(a, b)@.
pLeftParens :: Bool -> Parser LeftExpr
pLeftParens includeBit =
  try $
    parens $ do
      e <- pLeftExpr' includeBit
      rest <- many (try (lSymbol "," *> pLeftExpr' includeBit))
      case rest of
        [] -> pure e
        _ -> pure (tupleLeftExpr (e : rest))

pPattern :: Parser Pattern
pPattern = PLeftExpr <$> pLeftExpr

-- ---------------------------------------------------------------------------
-- Expressions

pExpr :: Parser Expr
pExpr =
  choice
    [ pExprLet,
      pExprCase,
      try (parens pExpr),
      ELeftExpr <$> pLeftExpr
    ]

pExprLet :: Parser Expr
pExprLet =
  ELet <$> (lKeyword "let" *> pLetBindings) <*> (spaceOrLineComment *> lKeyword "in" *> pExpr)

pExprCase :: Parser Expr
pExprCase =
  ECase
    <$> (lKeyword "case" *> pExpr)
    <*> (lKeyword "of" *> spaceOrLineComment *> pCaseArms)

pLetBindings :: Parser [(LeftExpr, Expr)]
pLetBindings =
  some $
    try $
      do
        spaceOrLineComment
        notFollowedBy (lKeyword "in")
        (,) <$> pLetPattern <*> (lSymbol "=" *> spaceOrLineComment *> pExpr)

pCaseArms :: Parser [(LeftExpr, Expr)]
pCaseArms =
  some $
    try $
      do
        spaceOrLineComment
        (,) <$> pLeftExpr <*> (lSymbol "->" *> spaceOrLineComment *> pExpr)

-- ---------------------------------------------------------------------------
-- Declarations and programs

pDecl :: Parser Decl
pDecl = do
  name <- lIdentifier
  lSymbol "::"
  ty <- pFunctionTypeExpr
  spaceOrLineComment
  clauses <- some (pFunClause name)
  pure $ Decl name ty clauses

pFunClause :: Identifier -> Parser FunClause
pFunClause name =
  try $
    do
      spaceOrLineComment
      n <- lIdentifier
      when (n /= name) $
        fail ("expected clause for " ++ name ++ " but got " ++ n)
      param <- pFunClauseParam
      lSymbol "="
      spaceOrLineComment
      rhs <- pExpr
      pure $ FunClause param rhs

pFunClauseParam :: Parser Pattern
pFunClauseParam =
  choice
    [ try (lookAhead (lSymbol "=")) >> pure PNoArg,
      pPattern
    ]

pProgram :: Parser Program
pProgram = Program <$> many (pDecl <* spaceOrLineComment)

parseProtoQfun :: FilePath -> String -> Either String Program
parseProtoQfun filename input =
  case parse (spaceOrLineComment *> pProgram <* eof) filename input of
    Left err -> Left (errorBundlePretty err)
    Right prog -> Right prog
