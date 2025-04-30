{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- XML
-}

module Parser.XML (
  parseXML,
  documentParser,
  headerParser,
  bodyParser,
  contentParser,
  titleAttrParser,
  optionalAuthorAttrParser,
  authorAttrParser,
  optionalDateAttrParser,
  dateAttrParser,
  paragraphParser,
  sectionParser,
  codeBlockParser,
  listParser,
  listItemParser
) where

import Parser.Types
import Parser.Basic
import Parser.Helpers
import Document
import Control.Applicative (many, (<|>))

parseXML :: String -> IO Document
parseXML input = case runParser documentParser input of
  Just (doc, "") -> return doc
  Just (_, rest) -> fail $ "Parser did not consume entire input. Remaining: "
    ++ take 50 rest
  Nothing -> fail "XML parsing failed"

documentParser :: Parser Document
documentParser = do
  _ <- stringP "<document>"
  _ <- whitespaceP
  header <- headerParser
  _ <- whitespaceP
  body <- bodyParser
  _ <- whitespaceP
  _ <- stringP "</document>"
  return $ Document header body

headerParser :: Parser Header
headerParser = do
  _ <- stringP "<header" <* whitespaceP
  titleStr <- titleAttrParser <* whitespaceP
  authorStr <- optionalAuthorAttrParser <* whitespaceP
  dateStr <- optionalDateAttrParser <* whitespaceP
  _ <- stringP ">" <* whitespaceP <* stringP "</header>"
  return $ Header titleStr authorStr dateStr

bodyParser :: Parser [Content]
bodyParser = do
  _ <- stringP "<body>"
  _ <- whitespaceP
  content <- many contentParser
  _ <- whitespaceP
  _ <- stringP "</body>"
  return content

contentParser :: Parser Content
contentParser = paragraphParser <|> sectionParser <|> codeBlockParser
  <|> listParser

titleAttrParser :: Parser String
titleAttrParser = do
  _ <- stringP "title="
  _ <- charP '"'
  titleStr <- parseUntil (== '"')
  _ <- charP '"'
  return titleStr

optionalAuthorAttrParser :: Parser (Maybe String)
optionalAuthorAttrParser = (Just <$> authorAttrParser) <|> pure Nothing

authorAttrParser :: Parser String
authorAttrParser = do
  _ <- stringP "author="
  _ <- charP '"'
  authorStr <- parseUntil (== '"')
  _ <- charP '"'
  return authorStr

optionalDateAttrParser :: Parser (Maybe String)
optionalDateAttrParser = (Just <$> dateAttrParser) <|> pure Nothing

dateAttrParser :: Parser String
dateAttrParser = do
  _ <- stringP "date="
  _ <- charP '"'
  dateStr <- parseUntil (== '"')
  _ <- charP '"'
  return dateStr

paragraphParser :: Parser Content
paragraphParser = do
  _ <- whitespaceP
  _ <- stringP "<paragraph>"
  content <- parseUntil (== '<')
  _ <- stringP "</paragraph>"
  _ <- whitespaceP
  return $ Paragraph content

sectionParser :: Parser Content
sectionParser = Section
  <$> (whitespaceP *> stringP "<section" *> whitespaceP *>
    optionalTitleAttrParser <* whitespaceP <* stringP ">")
  <*> (many contentParser <* stringP "</section>" <* whitespaceP)

optionalTitleAttrParser :: Parser (Maybe String)
optionalTitleAttrParser = (Just <$> titleAttrParser) <|> pure Nothing

codeBlockParser :: Parser Content
codeBlockParser = CodeBlock
  <$> (whitespaceP *> stringP "<codeblock" *> whitespaceP *> 
       optionalLangAttrParser <* whitespaceP <* stringP ">")
  <*> (parseUntil (== '<') <* stringP "</codeblock>" <* whitespaceP)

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
  _ <- whitespaceP
  _ <- stringP "<list>"
  items <- many listItemParser
  _ <- stringP "</list>"
  _ <- whitespaceP
  return $ List items

listItemParser :: Parser Content
listItemParser = do
  _ <- whitespaceP
  _ <- stringP "<item>"
  content <- parseUntil (== '<')
  _ <- stringP "</item>"
  _ <- whitespaceP
  return $ Item content
