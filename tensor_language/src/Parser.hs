module Parser (parseTensorLang) where

import AST (Circuit(..)) -- , MultiQubitGate(..), Steps(..)
import Control.Monad (void)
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
import Text.Megaparsec.Char (space)

type Parser = Parsec Void String

lexeme :: Parser a -> Parser a
lexeme p = p <* space

lInteger :: Parser Integer
lInteger =
  lexeme $ read <$> some (satisfy isDigit) <* notFollowedBy (satisfy isAlphaNum)


-- Vurder om jeg skal ha "∘", eller compose som ord/mulige ord i språket. 
keywords :: [String]
keywords =
  [ "I", "X", "Y", "Z", "H"
  ]

lString :: String -> Parser ()
lString s = lexeme $ void $ chunk s

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy (satisfy isAlphaNum)



pCircuit :: Parser Circuit
pCircuit = 
  choice[ 
      I <$> (lKeyword "I" *> lInteger),
      X <$> (lKeyword "X" *> lInteger)
    ]


parseTensorLang :: FilePath -> String -> Either String Circuit
parseTensorLang fname s = case parse (space *> pCircuit <* eof) fname s of
  Left err -> Left $ errorBundlePretty err
  Right x -> Right x