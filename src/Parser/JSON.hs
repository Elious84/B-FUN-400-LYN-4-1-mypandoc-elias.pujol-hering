{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- JSON
-}

module Parser.JSON (
  parseJSON,
  jsonDocumentParser,
  jsonHeaderParser,
  jsonBodyParser,
  jsonContentParser,
  jsonStringContent,
  jsonObjectContent,
  jsonSectionParser,
  jsonCodeBlockParser,
  jsonListParser,
  jsonListItemsParser,
  jsonListItemParser
) where

import Parser.Types
import Parser.Basic
import Parser.Helpers
import Document
import Control.Applicative ((<|>))

parseJSON :: String -> IO Document
parseJSON input = case runParser jsonDocumentParser input of
  Just (doc, "") -> return doc
  Just (_, rest) -> fail $ "Parser did not consume entire input. Remaining: " ++ take 50 rest
  Nothing -> fail "JSON parsing failed"

jsonDocumentParser :: Parser Document
jsonDocumentParser = do
  _ <- charP '{'
  _ <- whitespaceP
  _ <- stringP "\"header\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  header <- jsonHeaderParser
  _ <- whitespaceP
  _ <- charP ','
  _ <- whitespaceP
  _ <- stringP "\"body\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  body <- jsonBodyParser
  _ <- whitespaceP
  _ <- charP '}'
  return $ Document header body

jsonHeaderParser :: Parser Header
jsonHeaderParser = do
  _ <- charP '{'
  _ <- whitespaceP
  _ <- stringP "\"title\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '"'
  titleStr <- parseUntil (== '"')
  _ <- charP '"'
  _ <- whitespaceP
  authorStr <- optionalJsonAuthorParser
  _ <- whitespaceP
  dateStr <- optionalJsonDateParser
  _ <- whitespaceP
  _ <- charP '}'
  return $ Header titleStr authorStr dateStr

optionalJsonAuthorParser :: Parser (Maybe String)
optionalJsonAuthorParser = (do
  _ <- charP ','
  _ <- whitespaceP
  _ <- stringP "\"author\""
  _ <- charP '"'
  _ <- parseUntil (== '"')
  _ <- charP '"'
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '"'
  authorStr <- parseUntil (== '"')
  _ <- charP '"'
  return $ Just authorStr) <|> pure Nothing

optionalJsonDateParser :: Parser (Maybe String)
optionalJsonDateParser = (do
  _ <- charP ','
  _ <- whitespaceP
  _ <- stringP "\"date\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '"'
  dateStr <- parseUntil (== '"')
  _ <- charP '"'
  return $ Just dateStr) <|> pure Nothing

jsonBodyParser :: Parser [Content]
jsonBodyParser = do
  _ <- charP '['
  _ <- whitespaceP
  content <- jsonContentListParser
  _ <- whitespaceP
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
  _ <- whitespaceP
  _ <- stringP "\"section\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '{'
  _ <- whitespaceP
  _ <- stringP "\"title\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '"'
  titleStr <- parseUntil (== '"')
  _ <- charP '"'
  _ <- whitespaceP
  _ <- charP ','
  _ <- whitespaceP
  _ <- stringP "\"content\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  content <- jsonBodyParser
  _ <- whitespaceP
  _ <- charP '}'
  _ <- whitespaceP
  _ <- charP '}'
  return $ Section (Just titleStr) content

jsonCodeBlockParser :: Parser Content
jsonCodeBlockParser = do
  _ <- charP '{'
  _ <- whitespaceP
  _ <- stringP "\"codeblock\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '{'
  _ <- whitespaceP
  _ <- stringP "\"language\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '"'
  lang <- parseUntil (== '"')
  _ <- charP '"'
  _ <- whitespaceP
  _ <- charP ','
  _ <- whitespaceP
  _ <- stringP "\"code\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '"'
  code <- parseUntil (== '"')
  _ <- charP '"'
  _ <- whitespaceP
  _ <- charP '}'
  _ <- whitespaceP
  _ <- charP '}'
  return $ CodeBlock (Just lang) code

jsonListParser :: Parser Content
jsonListParser = do
  _ <- charP '{'
  _ <- whitespaceP
  _ <- stringP "\"list\""
  _ <- whitespaceP
  _ <- charP ':'
  _ <- whitespaceP
  _ <- charP '['
  _ <- whitespaceP
  items <- jsonListItemsParser
  _ <- whitespaceP
  _ <- charP ']'
  _ <- whitespaceP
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