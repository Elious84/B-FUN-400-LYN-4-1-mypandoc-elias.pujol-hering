{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Basic
-}

module Parser.Basic (
  charP,
  stringP,
  anyCharP,
  satisfy,
  whitespaceP,
  betweenString,
  afterAttr
) where

import Data.Char
import Parser.Types
import Control.Applicative (many, (<|>))

charP :: Char -> Parser Char
charP c = Parser $ \input -> case input of
  (x:xs) | x == c -> Just (c, xs)
  _ -> Nothing

stringP :: String -> Parser String
stringP [] = pure []
stringP (c:cs) = (:) <$> charP c <*> stringP cs

anyCharP :: Parser Char
anyCharP = Parser $ \input -> case input of
  (x:xs) -> Just (x, xs)
  _ -> Nothing

satisfy :: (Char -> Bool) -> Parser Char
satisfy predicate = Parser $ \input -> case input of
  (x:xs) | predicate x -> Just (x, xs)
  _ -> Nothing

whitespaceP :: Parser String
whitespaceP = many (satisfy isWhitespace)
  where isWhitespace c = c == ' ' || c == '\n' || c == '\t' || c == '\r'

betweenString :: String -> String -> Parser String
betweenString _ [] = Parser $ \_ -> Nothing
betweenString start (endChar:restEnd) = do
  _ <- stringP start
  content <- many (satisfy (/= endChar))
  _ <- stringP (endChar:restEnd)
  return content

-- Parse les attributs après une chaîne de caractères
-- Cette fonction recherche les préfixes spécifiés dans la chaîne d'entrée
-- et extrait la valeur qui suit le dernier préfixe trouvé.
afterAttr :: [String] -> Parser String
afterAttr [] = pure ""
afterAttr prefixes = findPrefixes prefixes >> extractValue

-- Recherche les préfixes dans la chaîne d'entrée
findPrefixes :: [String] -> Parser ()
findPrefixes [] = return ()
findPrefixes prefixes = skipUntil prefixes <|> (anyCharP >>
  findPrefixes prefixes)
  where
    skipUntil [] = return ()
    skipUntil (p:ps) = whitespaceP *> stringP p *> whitespaceP *> skipUntil ps

-- Extrait la valeur après le dernier préfixe trouvé
extractValue :: Parser String
extractValue = whitespaceP *> (separatorValue <|> parseByFirstChar <|> lineContent)

-- Parse les valeurs après un séparateur
parseByFirstChar :: Parser String
parseByFirstChar = do
  nextChar <- peekAhead
  case nextChar of
    Just '=' -> processEquals
    Just ':' -> processColon
    Just '"' -> quotedString
    Just '{' -> processObject
    Just '[' -> processArray
    Just '<' -> processTag
    _        -> lineContent

-- Fonction pour traiter les séparateurs '=' et ':'
processEquals :: Parser String
processEquals = charP '=' *> whitespaceP *> parseAfterSeparator

-- Fonction pour traiter les séparateurs ':' et ':'
processColon :: Parser String
processColon = charP ':' *> whitespaceP *> parseAfterSeparator

-- Fonction pour traiter les valeurs après un séparateur
parseAfterSeparator :: Parser String
parseAfterSeparator = quotedString <|> lineContent <|> simpleValue

-- Fonction pour traiter les chaînes de caractères entre guillemets
quotedString :: Parser String
quotedString = charP '"' *> many (satisfy (/= '"')) <* charP '"'

-- Fonction pour traiter les objets JSON
processObject :: Parser String
processObject = charP '{' *> balancedContent '{' '}'

-- Fonction pour traiter les tableaux JSON
processArray :: Parser String
processArray = charP '[' *> balancedContent '[' ']'

-- Fonction pour traiter les balises HTML
processTag :: Parser String
processTag = do
  _ <- charP '<'
  tagName <- many (satisfy (/= '>'))
  _ <- charP '>'
  content <- many (satisfy (/= '<'))
  _ <- stringP ("</" ++ takeWhile (/= ' ') tagName ++ ">")
  return content

-- Fonction pour traiter les valeurs simples
simpleValue :: Parser String
simpleValue = many (satisfy isSimpleChar)
  where isSimpleChar c = not (isSpace c) && c /= '>' && c /= '/' && c /= ','
                        && c /= '\n'

-- Fonction pour traiter les valeurs simples sur une ligne
lineContent :: Parser String
lineContent = many (satisfy (/= '\n'))

-- Fonction pour traiter les valeurs séparées par des virgules
separatorValue :: Parser String
separatorValue = do
  _ <- optional (charP '"')
  _ <- whitespaceP *> charP ':' *> whitespaceP
  quotedString <|> lineContent <|> simpleValue

-- Fonction pour traiter les valeurs séparées par des virgules
optional :: Parser a -> Parser (Maybe a)
optional p = Parser $ \input -> case runParser p input of
  Just (x, rest) -> Just (Just x, rest)
  Nothing -> Just (Nothing, input)

-- Fonction pour traiter les valeurs séparées par des virgules
peekAhead :: Parser (Maybe Char)
peekAhead = Parser $ \input -> case input of
  (x:_) -> Just (Just x, input)
  []    -> Just (Nothing, input)

-- Fonction pour traiter les valeurs entre accolades
balancedContent :: Char -> Char -> Parser String
balancedContent open close = Parser $ \input ->
  let
    go :: Int -> String -> String -> Maybe (String, String)
    go _ _ [] = Nothing
    go 0 acc rest = Just (reverse acc, rest)
    go depth acc (c:cs)
      | c == open  = go (depth + 1) (c:acc) cs
      | c == close = go (depth - 1) (c:acc) cs
      | otherwise  = go depth (c:acc) cs
  in
  go 1 [] input