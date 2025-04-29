{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Markdown
-}

module Parser.Markdown where

import Parser.Types
import Parser.Basic
import Document
import Parser.Helpers
import Control.Applicative (many, (<|>))

parseMarkdown :: String -> IO Document
parseMarkdown input = case runParser markdownDocumentParser input of
  Just (doc, "") -> return doc
  Just (_, rest) -> fail $ "Parser did not consume entire input. Remaining: " ++ take 50 rest
  Nothing -> fail "Markdown parsing failed"

markdownDocumentParser :: Parser Document
markdownDocumentParser = do
  header <- markdownHeaderParser
  body <- markdownBodyParser
  return $ Document header body

markdownHeaderParser :: Parser Header
markdownHeaderParser = do
  _ <- stringP "---"
  whitespaceP
  title <- markdownTitleParser
  whitespaceP
  author <- optionalMarkdownAuthorParser
  whitespaceP
  date <- optionalMarkdownDateParser
  whitespaceP
  _ <- stringP "---"
  whitespaceP
  return $ Header title author date

markdownTitleParser :: Parser String
markdownTitleParser = do
  _ <- stringP "title:"
  whitespaceP
  parseUntil (\c -> c == '\n' || c == '\r')

optionalMarkdownAuthorParser :: Parser (Maybe String)
optionalMarkdownAuthorParser = (do
  _ <- stringP "author:"
  whitespaceP
  author <- parseUntil (\c -> c == '\n' || c == '\r')
  whitespaceP
  return $ Just author) <|> pure Nothing

optionalMarkdownDateParser :: Parser (Maybe String)
optionalMarkdownDateParser = (do
  _ <- stringP "date:"
  whitespaceP
  date <- parseUntil (\c -> c == '\n' || c == '\r')
  whitespaceP
  return $ Just date) <|> pure Nothing

markdownBodyParser :: Parser [Content]
markdownBodyParser = many markdownContentParser

markdownContentParser :: Parser Content
markdownContentParser = markdownParagraphParser <|> markdownHeadingParser <|> markdownCodeBlockParser <|> markdownListParser

markdownParagraphParser :: Parser Content
markdownParagraphParser = do
  content <- parseUntil (\c -> c == '\n' || c == '#' || c == '`' || c == '-')
  whitespaceP
  return $ Paragraph content

markdownHeadingParser :: Parser Content
markdownHeadingParser = do
  _ <- stringP "#"
  whitespaceP
  title <- parseUntil (\c -> c == '\n' || c == '\r')
  whitespaceP
  content <- many markdownContentParser
  return $ Section (Just title) content

markdownCodeBlockParser :: Parser Content
markdownCodeBlockParser = do
  _ <- stringP "```"
  lang <- parseUntil (\c -> c == '\n' || c == '\r')
  whitespaceP
  code <- parseUntil (== '`')
  _ <- stringP "```"
  whitespaceP
  return $ CodeBlock (if null lang then Nothing else Just lang) code

markdownListParser :: Parser Content
markdownListParser = do
  items <- many markdownListItemParser
  return $ List items

markdownListItemParser :: Parser Content
markdownListItemParser = do
  _ <- stringP "- "
  content <- parseUntil (\c -> c == '\n' || c == '\r')
  whitespaceP
  return $ Item content