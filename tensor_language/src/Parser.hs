module Parser (parseTensorLang) where

import AST (Exp(..), Circuit(..))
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
  [ "gate with", "qubits:", "I", "X", "Y", "Z", "H"
  ]

lString :: String -> Parser ()
lString s = lexeme $ void $ chunk s

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy (satisfy isAlphaNum)



pCircuit :: Parser Circuit
pCircuit = 
  choice[ 
      I <$> (lKeyword "I" *> lInteger),
      X <$> (lKeyword "X" *> lInteger),
      Y <$> (lKeyword "Y" *> lInteger),
      Z <$> (lKeyword "Z" *> lInteger),
      H <$> (lKeyword "H" *> lInteger)
    ]

-- Sjekk om jeg må ha en end char for å vite når en gate slutter, eller om jeg kan bare ha space og newline som separatorer.
-- Hvordan legge : som en del av språket?
-- Hvordan vil jeg at språket skal se ut? Mer Python, Haskell eller C aktig? 
pExp :: Parser Exp
pExp = Circuit <$> (lKeyword "gate with" *> lInteger <* lKeyword "qubits:") <*> pCircuit

parseTensorLang :: FilePath -> String -> Either String Exp
parseTensorLang fname s = case parse (space *> pExp <* eof) fname s of
  Left err -> Left $ errorBundlePretty err
  Right x -> Right x