module Parser (parseTensorLang) where

import AST 
  ( Decl (..),
    Expr (..),
    FunClause (..),
    Identifier,
    InfixOp (..),
    LetBinding (..),
    Pattern (..),
    Program (..),
    TypeExpr (..),
  )
import Control.Applicative ((<|>))
import Control.Monad (void, when)
import Data.Char (isAlpha, isAlphaNum, isDigit)
import Data.Void (Void)
import Text.Megaparsec
  ( Parsec,
    choice,
    chunk,
    eof,
    errorBundlePretty,
    many,
    notFollowedBy,
    parse,
    satisfy,
    some,
    try,
  )
import Text.Megaparsec.Char (space, spaceChar)
import Text.Megaparsec.Char.Lexer (skipLineComment)

type Parser = Parsec Void String

horizontalSpace :: Parser ()
horizontalSpace = void $ many (satisfy (\c -> c == ' ' || c == '\t'))

-- | Skip whitespace and line comments (@--@). Do not use @L.space (many spaceChar)@:
-- that form succeeds without consuming and loops forever.
sc :: Parser ()
sc = void $ many $ void spaceChar <|> skipLineComment "--"

lexeme :: Parser a -> Parser a
lexeme p = p <* horizontalSpace

lInteger :: Parser Integer
lInteger =
  lexeme $ read <$> some (satisfy isDigit) <* notFollowedBy identTailChar

identTailChar :: Parser Char
identTailChar = satisfy (\c -> isAlphaNum c || c == '_' || c == '\'')

keywords :: [String]
keywords =
  [ "let",
    "in",
    "case",
    "of",
    "Unrev"
  ]

lIdentifier :: Parser Identifier
lIdentifier = lexeme $ try $ do
  c <- satisfy isAlpha
  cs <- many identTailChar
  let name = c : cs
  if name `elem` keywords
    then fail $ "reserved keyword used as name: " ++ name
    else return name

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy identTailChar

lSymbol :: String -> Parser ()
lSymbol s = lexeme $ void $ chunk s

-- | Single colon for list cons / pattern cons, not part of @::@.
lColonCons :: Parser ()
lColonCons =
  lexeme $
    void $
      try $
        satisfy (== ':') <* notFollowedBy (satisfy (== ':'))

-- ---------------------------------------------------------------------------
-- Types

pTypeExpr :: Parser TypeExpr
pTypeExpr = pTypeFun

-- | Right-associative @->@ (e.g. @a -> b -> c@ as @a -> (b -> c)@).
pTypeFun :: Parser TypeExpr
pTypeFun = do
  lhs <- pTypeRev
  choice
    [ TNonReversibleFunction lhs <$> (lSymbol "->" *> pTypeFun),
      pure lhs
    ]

-- | Reversible arrow between types (@<->@).
pTypeRev :: Parser TypeExpr
pTypeRev = do
  lhs <- pTypeAtom
  choice
    [ TReversibleFunction lhs <$> (try (lSymbol "<->") *> pTypeAtom),
      pure lhs
    ]

pTypeAtom :: Parser TypeExpr
pTypeAtom =
  choice
    [ TParen <$> (lSymbol "(" *> pTypeExpr <* lSymbol ")"),
      TUnrev <$> (lKeyword "Unrev" *> pTypeAtom),
      pTypeBrackets,
      TConstructor <$> lIdentifier,
      TConstructor . show <$> lInteger
    ]

-- | @[T]@ (list-like) or @[T, n]@ (fixed-size @TVec@); otherwise @TMultiArg@.
pTypeBrackets :: Parser TypeExpr
pTypeBrackets = do
  lSymbol "["
  choice
    [ TMultiArg [] <$ lSymbol "]",
      do
        t <- pTypeExpr
        ts <- many (lSymbol "," *> pTypeExpr)
        lSymbol "]"
        classify (t : ts)
    ]
  where
    classify :: [TypeExpr] -> Parser TypeExpr
    classify parts =
      case parts of
        [single] -> pure (TList single)
        [a, b] | Just n <- readVecSize b -> pure (TVec a n)
        xs -> pure (TMultiArg xs)

    readVecSize :: TypeExpr -> Maybe Integer
    readVecSize (TConstructor s)
      | all isDigit s = Just (read s)
    readVecSize _ = Nothing

-- ---------------------------------------------------------------------------
-- Patterns

pPattern :: Parser Pattern
pPattern = pPatCons

pPatCons :: Parser Pattern
pPatCons = chainr1 pPatAtom ((\x y -> PCons x y) <$ lColonCons)

pPatAtom :: Parser Pattern
pPatAtom =
  choice
    [ PInteger <$> try lInteger,
      PList <$> pPatList,
      PVar <$> lIdentifier,
      lSymbol "(" *> pPattern <* lSymbol ")"
    ]

pPatList :: Parser [Pattern]
pPatList = do
  lSymbol "["
  choice
    [ [] <$ lSymbol "]",
      do
        p <- pPattern
        ps <- many (lSymbol "," *> pPattern)
        lSymbol "]"
        pure (p : ps)
    ]

-- ---------------------------------------------------------------------------
-- Expressions

pExpr :: Parser Expr
pExpr = pExprSeq

pExprSeq :: Parser Expr
pExprSeq = chainl1 pExprCons ((\x y -> EInfix OpSeq x y) <$ try (lSymbol ">>"))

pExprCons :: Parser Expr
pExprCons = chainr1 pExprTensor ((\x y -> EInfix OpCons x y) <$ lColonCons)

pExprTensor :: Parser Expr
pExprTensor = chainl1 pExprApp ((\x y -> EInfix OpTensor x y) <$ lSymbol "^")

pExprApp :: Parser Expr
pExprApp = do
  x <- pExprAtom
  xs <-
    many $
      try $
        notFollowedBy (satisfy (== '\n')) *> pExprAtom
  pure $ foldl EApp x xs

pExprAtom :: Parser Expr
pExprAtom =
  choice
    [ ELit <$> try lInteger,
      ELet <$> (lKeyword "let" *> pLetBindings) <*> (sc *> lKeyword "in" *> pExpr),
      ECase <$> (lKeyword "case" *> pExpr) <*> (lKeyword "of" *> sc *> pCaseArms),
      EList <$> pExprList,
      EParen <$> (lSymbol "(" *> pExpr <* lSymbol ")"),
      EVar <$> lIdentifier
    ]

pExprList :: Parser [Expr]
pExprList = do
  lSymbol "["
  choice
    [ [] <$ lSymbol "]",
      do
        e <- pExpr
        es <- many (lSymbol "," *> pExpr)
        lSymbol "]"
        pure (e : es)
    ]

pLetBindings :: Parser [LetBinding]
pLetBindings =
  some $
    try $
      do
        sc
        notFollowedBy (try $ chunk "in" <* notFollowedBy identTailChar)
        LetBinding <$> pPattern <*> (lSymbol "=" *> sc *> pExpr)

pCaseArms :: Parser [(Pattern, Expr)]
pCaseArms =
  some $
    try $
      do
        sc
        (,) <$> pPattern <*> (lSymbol "->" *> sc *> pExpr)

-- ---------------------------------------------------------------------------
-- Declarations and programs

pDecl :: Parser Decl
pDecl = do
  name <- lIdentifier
  lSymbol "::"
  ty <- pTypeExpr
  sc
  clauses <- some (pFunClause name)
  pure $ Decl name ty clauses

pFunClause :: Identifier -> Parser FunClause
pFunClause name =
  try $
    do
      sc
      n <- lIdentifier
      when (n /= name) $
        fail ("expected clause for " ++ name ++ " but got " ++ n)
      ps <- many pPattern
      lSymbol "="
      sc
      rhs <- pExpr
      pure $ FunClause ps rhs

pProgram :: Parser Program
pProgram = Program <$> many (pDecl <* sc)

parseTensorLang :: FilePath -> String -> Either String Program
parseTensorLang filename input =
  case parse (sc *> pProgram <* eof) filename input of
    Left err -> Left (errorBundlePretty err)
    Right prog -> Right prog

-- ---------------------------------------------------------------------------
-- Small combinators (Parsec-style @chainl1@ / @chainr1@)

chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = p >>= go
  where
    go acc =
      choice
        [ do
            f <- op
            rhs <- p
            go (f acc rhs),
          pure acc
        ]

chainr1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainr1 p op =
  p >>= \x ->
    choice
      [ do
          f <- op
          y <- chainr1 p op
          pure (f x y),
        pure x
      ]
