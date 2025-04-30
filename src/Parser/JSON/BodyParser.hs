{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- bodyParser.hs
--}

module Parser.JSON.BodyParser (
  jsonBodyParser,
  jsonContentListParser,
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
import Parser.JSON.HeaderParser
import Document
import Control.Applicative ((<|>))

jsonBodyParser :: Parser [Content]
jsonBodyParser = do
  _ <- afterAttr ["["]
  content <- jsonContentListParser
  _ <- afterAttr ["]"]
  return content

jsonContentListParser :: Parser [Content]
jsonContentListParser = jsonContentParser `sepBy`
  (whitespaceP *> charP ',' <* whitespaceP)

jsonContentParser :: Parser Content
jsonContentParser = jsonStringContent <|> jsonObjectContent

jsonStringContent :: Parser Content
jsonStringContent = do
  _ <- charP '"'
  content <- parseUntil (== '"')
  _ <- charP '"'
  return $ Paragraph content

jsonObjectContent :: Parser Content
jsonObjectContent = jsonSectionParser <|> jsonCodeBlockParser <|>
  jsonListParser

-- Parse section content
jsonSectionContentParser :: Parser [Content]
jsonSectionContentParser = do
  _ <- afterAttr ["\"content\"", ":"]
  jsonBodyParser

-- Parse a complete section
jsonSectionParser :: Parser Content
jsonSectionParser = do
  _ <- afterAttr ["\"section\"", "{"]
  titleStr <- jsonTitleParser
  content <- jsonSectionContentParser
  _ <- afterAttr ["}", "}"]
  return $ Section (Just titleStr) content
-- Parse code block language
jsonCodeBlockLanguageParser :: Parser String
jsonCodeBlockLanguageParser = do
  _ <- afterAttr ["\"language\"", "\""]
  lang <- parseUntil (== '"')
  _ <- charP '"'
  return lang

-- Parse code block content
jsonCodeBlockContentParser :: Parser String
jsonCodeBlockContentParser = do
  _ <- afterAttr ["\"code\"", "\""]
  code <- parseUntil (== '"')
  _ <- charP '"'
  return code

-- Parse a complete code block
jsonCodeBlockParser :: Parser Content
jsonCodeBlockParser = do
  _ <- afterAttr ["\"codeblock\"", "{"]
  lang <- jsonCodeBlockLanguageParser
  code <- jsonCodeBlockContentParser
  _ <- afterAttr ["}", "}"]
  return $ CodeBlock (Just lang) code

jsonListParser :: Parser Content
jsonListParser = do
  _ <- afterAttr ["\"list\"", "["]
  items <- jsonListItemsParser
  _ <- afterAttr ["}"]
  return $ List items

jsonListItemsParser :: Parser [Content]
jsonListItemsParser = jsonListItemParser `sepBy` (whitespaceP *> charP ',' <*
  whitespaceP)

jsonListItemParser :: Parser Content
jsonListItemParser = do
  _ <- charP '"'
  content <- parseUntil (== '"')
  _ <- charP '"'
  return $ Item content