{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- XML
-}

module Parser.XML where

import Parser.Types
import Parser.Basic
import Parser.Helpers
import Document
import Control.Applicative (many, (<|>))

parseXML :: String -> IO Document
parseXML input = case runParser documentParser input of
  Just (doc, "") -> return doc
  Just (_, rest) -> fail $ "Parser did not consume entire input. Remaining: " ++ take 50 rest
  Nothing -> fail "XML parsing failed"

documentParser :: Parser Document
documentParser = do
  _ <- stringP "<document>"
  whitespaceP
  header <- headerParser
  whitespaceP
  body <- bodyParser
  whitespaceP
  _ <- stringP "</document>"
  return $ Document header body

headerParser :: Parser Header
headerParser = do
  _ <- stringP "<header"
  whitespaceP
  title <- titleAttrParser
  whitespaceP
  author <- optionalAuthorAttrParser
  whitespaceP
  date <- optionalDateAttrParser
  whitespaceP
  _ <- stringP ">"
  whitespaceP
  _ <- stringP "</header>"
  return $ Header title author date

bodyParser :: Parser [Content]
bodyParser = do
  _ <- stringP "<body>"
  whitespaceP
  content <- many contentParser
  whitespaceP
  _ <- stringP "</body>"
  return content

contentParser :: Parser Content
contentParser = paragraphParser <|> sectionParser <|> codeBlockParser <|> listParser

titleAttrParser :: Parser String
titleAttrParser = do
  _ <- stringP "title="
  _ <- charP '"'
  title <- parseUntil (== '"')
  _ <- charP '"'
  return title

optionalAuthorAttrParser :: Parser (Maybe String)
optionalAuthorAttrParser = (Just <$> authorAttrParser) <|> pure Nothing

authorAttrParser :: Parser String
authorAttrParser = do
  _ <- stringP "author="
  _ <- charP '"'
  author <- parseUntil (== '"')
  _ <- charP '"'
  return author

optionalDateAttrParser :: Parser (Maybe String)
optionalDateAttrParser = (Just <$> dateAttrParser) <|> pure Nothing

dateAttrParser :: Parser String
dateAttrParser = do
  _ <- stringP "date="
  _ <- charP '"'
  date <- parseUntil (== '"')
  _ <- charP '"'
  return date

paragraphParser :: Parser Content
paragraphParser = do
  whitespaceP
  _ <- stringP "<paragraph>"
  content <- parseUntil (== '<')
  _ <- stringP "</paragraph>"
  whitespaceP
  return $ Paragraph content

sectionParser :: Parser Content
sectionParser = do
  whitespaceP
  _ <- stringP "<section"
  whitespaceP
  title <- optionalTitleAttrParser
  whitespaceP
  _ <- stringP ">"
  content <- many contentParser
  _ <- stringP "</section>"
  whitespaceP
  return $ Section title content

optionalTitleAttrParser :: Parser (Maybe String)
optionalTitleAttrParser = (Just <$> titleAttrParser) <|> pure Nothing

codeBlockParser :: Parser Content
codeBlockParser = do
  whitespaceP
  _ <- stringP "<codeblock"
  whitespaceP
  lang <- optionalLangAttrParser
  whitespaceP
  _ <- stringP ">"
  code <- parseUntil (== '<')
  _ <- stringP "</codeblock>"
  whitespaceP
  return $ CodeBlock lang code

optionalLangAttrParser :: Parser (Maybe String)
optionalLangAttrParser = (Just <$> langAttrParser) <|> pure Nothing

langAttrParser :: Parser String
langAttrParser = do
  _ <- stringP "language="
  _ <- charP '"'
  lang <- parseUntil (== '"')
  _ <- charP '"'
  return lang

listParser :: Parser Content
listParser = do
  whitespaceP
  _ <- stringP "<list>"
  items <- many listItemParser
  _ <- stringP "</list>"
  whitespaceP
  return $ List items

listItemParser :: Parser Content
listItemParser = do
  whitespaceP
  _ <- stringP "<item>"
  content <- parseUntil (== '<')
  _ <- stringP "</item>"
  whitespaceP
  return $ Item content
