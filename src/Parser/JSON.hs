{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- JSON
-}

module Parser.JSON where

import Parser.Types
import Parser.Basic
import Parser.Helpers
import Document
import Control.Applicative (many, (<|>))

parseJSON :: String -> IO Document
parseJSON input = case runParser jsonDocumentParser input of
  Just (doc, "") -> return doc
  Just (_, rest) -> fail $ "Parser did not consume entire input. Remaining: " ++ take 50 rest
  Nothing -> fail "JSON parsing failed"

jsonDocumentParser :: Parser Document
jsonDocumentParser = do
  _ <- charP '{'
  whitespaceP
  _ <- stringP "\"header\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  header <- jsonHeaderParser
  whitespaceP
  _ <- charP ','
  whitespaceP
  _ <- stringP "\"body\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  body <- jsonBodyParser
  whitespaceP
  _ <- charP '}'
  return $ Document header body

jsonHeaderParser :: Parser Header
jsonHeaderParser = do
  _ <- charP '{'
  whitespaceP
  _ <- stringP "\"title\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '"'
  title <- parseUntil (== '"')
  _ <- charP '"'
  whitespaceP
  author <- optionalJsonAuthorParser
  whitespaceP
  date <- optionalJsonDateParser
  whitespaceP
  _ <- charP '}'
  return $ Header title author date

optionalJsonAuthorParser :: Parser (Maybe String)
optionalJsonAuthorParser = (do
  _ <- charP ','
  whitespaceP
  _ <- stringP "\"author\""
  _ <- charP '"'
  title <- parseUntil (== '"')
  _ <- charP '"'
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '"'
  author <- parseUntil (== '"')
  _ <- charP '"'
  return $ Just author) <|> pure Nothing

optionalJsonDateParser :: Parser (Maybe String)
optionalJsonDateParser = (do
  _ <- charP ','
  whitespaceP
  _ <- stringP "\"date\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '"'
  date <- parseUntil (== '"')
  _ <- charP '"'
  return $ Just date) <|> pure Nothing

jsonBodyParser :: Parser [Content]
jsonBodyParser = do
  _ <- charP '['
  whitespaceP
  content <- jsonContentListParser
  whitespaceP
  _ <- charP ']'
  return content

jsonContentListParser :: Parser [Content]
jsonContentListParser = jsonContentParser `sepBy` (whitespaceP *> charP ',' <* whitespaceP)

jsonContentParser :: Parser Content
jsonContentParser = jsonStringContent <|> jsonObjectContent

jsonStringContent :: Parser Content
jsonStringContent = do
  _ <- charP '"'
  content <- parseUntil (== '"')
  _ <- charP '"'
  return $ Paragraph content

jsonObjectContent :: Parser Content
jsonObjectContent = jsonSectionParser <|> jsonCodeBlockParser <|> jsonListParser

jsonSectionParser :: Parser Content
jsonSectionParser = do
  _ <- charP '{'
  whitespaceP
  _ <- stringP "\"section\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '{'
  whitespaceP
  _ <- stringP "\"title\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '"'
  title <- parseUntil (== '"')
  _ <- charP '"'
  whitespaceP
  _ <- charP ','
  whitespaceP
  _ <- stringP "\"content\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  content <- jsonBodyParser
  whitespaceP
  _ <- charP '}'
  whitespaceP
  _ <- charP '}'
  return $ Section (Just title) content

jsonCodeBlockParser :: Parser Content
jsonCodeBlockParser = do
  _ <- charP '{'
  whitespaceP
  _ <- stringP "\"codeblock\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '{'
  whitespaceP
  _ <- stringP "\"language\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '"'
  lang <- parseUntil (== '"')
  _ <- charP '"'
  whitespaceP
  _ <- charP ','
  whitespaceP
  _ <- stringP "\"code\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '"'
  code <- parseUntil (== '"')
  _ <- charP '"'
  whitespaceP
  _ <- charP '}'
  whitespaceP
  _ <- charP '}'
  return $ CodeBlock (Just lang) code

jsonListParser :: Parser Content
jsonListParser = do
  _ <- charP '{'
  whitespaceP
  _ <- stringP "\"list\""
  whitespaceP
  _ <- charP ':'
  whitespaceP
  _ <- charP '['
  whitespaceP
  items <- jsonListItemsParser
  whitespaceP
  _ <- charP ']'
  whitespaceP
  _ <- charP '}'
  return $ List items

jsonListItemsParser :: Parser [Content]
jsonListItemsParser = jsonListItemParser `sepBy` (whitespaceP *> charP ',' <* whitespaceP)

jsonListItemParser :: Parser Content
jsonListItemParser = do
  _ <- charP '"'
  content <- parseUntil (== '"')
  _ <- charP '"'
  return $ Item content