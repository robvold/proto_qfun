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
-- Declaration types: bare type, @->@, or @<->@ with a single type (or tuple) on
-- each side. Parentheses around a single type are stripped

pFunctionTypeExpr :: Parser FunctionTypeExpression
pFunctionTypeExpr = do
  lhs <- pTypeAtom
  choice
    [ TNonReversibleFunction lhs <$> (lSymbol "->" *> pTypeAtom),
      TReversibleFunction lhs <$> (lSymbol "<->" *> pTypeAtom),
      pure $ TNonReversibleFunctionNoArg lhs
    ]

pTypeAtom :: Parser TypeExpr
pTypeAtom = pTypeParens <|> pTypeAtomSimple

pTypeParens :: Parser TypeExpr
pTypeParens =
  try $
    parens $ do
      t <- pTypeAtom
      rest <- many (try (lSymbol "," *> pTypeAtom))
      case rest of
        [] -> pure t
        _ -> pure (TTuple (t : rest))

pTypeAtomSimple :: Parser TypeExpr
pTypeAtomSimple = do
  name <- lIdentifier
  t <- case name of
    "Bit" -> pure (TPrim TBit)
    "Qubit" -> pure (TPrim TQubit)
    _ -> fail $ "unknown type: " ++ name
  choice
    [ TVec t <$> brackets lDecimal,
      pure t
    ]

-- ---------------------------------------------------------------------------
-- Left-expressions
--
-- Bracket lists [q0, q1] and cons x:xs desugar to the same AST
-- Juxtaposition is always @PApply@

pLeftExpr :: Parser LeftExpr
pLeftExpr = makeExprParser pLeftAtom [[InfixR (PCons <$ lColonCons)]]

pLeftAtom :: Parser LeftExpr
pLeftAtom =
  choice
    [ pLeftList,
      pBitLit,
      pQinit,
      try pLeftApply,
      PName <$> lIdentifier,
      pLeftParens
    ]

pLeftList :: Parser LeftExpr
pLeftList =
  brackets $
    choice
      [ try $ do
          e <- pLeftExpr
          rest <- many (lSymbol "," *> pLeftExpr)
          pure $ listLeftExpr (e : rest),
        pure PNil
      ]

pBitLit :: Parser LeftExpr
pBitLit = do
  n <- try lDecimal
  if n == 0 || n == 1
    then pure (PBitLit n)
    else fail "numbers are only allowed as the qinit size"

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

pLeftApply :: Parser LeftExpr
pLeftApply = do
  callee <- pCallee
  horizontalSpace
  arg <- pLeftAppArg
  pure (PApply callee arg)

pLeftAppArg :: Parser LeftExpr
pLeftAppArg =
  choice
    [ pLeftList,
      pBitLit,
      pQinit,
      PName <$> lIdentifier,
      pLeftParens
    ]

-- | Parentheses: grouping stripped, or tuple @(a, b)@.
pLeftParens :: Parser LeftExpr
pLeftParens =
  try $
    parens $ do
      e <- pLeftExpr
      rest <- many (try (lSymbol "," *> pLeftExpr))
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

-- TODO: Merg this into pExprLet
pLetBindings :: Parser [(LeftExpr, Expr)]
pLetBindings =
  some $
    try $
      do
        spaceOrLineComment
        notFollowedBy (lKeyword "in")
        (,) <$> pLeftExpr <*> (lSymbol "=" *> spaceOrLineComment *> pExpr)

-- TODO: Merg this into pExprCase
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
