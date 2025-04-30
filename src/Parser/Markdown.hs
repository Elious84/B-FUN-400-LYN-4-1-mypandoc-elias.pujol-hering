{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Markdown
-}

module Parser.Markdown (
  parseMarkdown,
  markdownDocumentParser,
  markdownHeaderParser,
  markdownBodyParser,
  markdownContentParser,
  markdownParagraphParser,
  markdownHeadingParser,
  markdownCodeBlockParser,
  markdownListParser,
  markdownListItemParser
) where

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
  _ <- whitespaceP
  titleStr <- markdownTitleParser
  _ <- whitespaceP
  authorStr <- optionalMarkdownAuthorParser
  _ <- whitespaceP
  dateStr <- optionalMarkdownDateParser
  _ <- whitespaceP
  _ <- stringP "---"
  _ <- whitespaceP
  return $ Header titleStr authorStr dateStr

markdownTitleParser :: Parser String
markdownTitleParser = do
  _ <- stringP "title:"
  _ <- whitespaceP
  parseUntil (\c -> c == '\n' || c == '\r')

optionalMarkdownAuthorParser :: Parser (Maybe String)
optionalMarkdownAuthorParser = (do
  _ <- stringP "author:"
  _ <- whitespaceP
  authorStr <- parseUntil (\c -> c == '\n' || c == '\r')
  _ <- whitespaceP
  return $ Just authorStr) <|> pure Nothing

optionalMarkdownDateParser :: Parser (Maybe String)
optionalMarkdownDateParser = (do
  _ <- stringP "date:"
  _ <- whitespaceP
  dateStr <- parseUntil (\c -> c == '\n' || c == '\r')
  _ <- whitespaceP
  return $ Just dateStr) <|> pure Nothing

markdownBodyParser :: Parser [Content]
markdownBodyParser = many markdownContentParser

markdownContentParser :: Parser Content
markdownContentParser = markdownParagraphParser <|> markdownHeadingParser <|> markdownCodeBlockParser <|> markdownListParser

markdownParagraphParser :: Parser Content
markdownParagraphParser = do
  content <- parseUntil (\c -> c == '\n' || c == '#' || c == '`' || c == '-')
  _ <- whitespaceP
  return $ Paragraph content

markdownHeadingParser :: Parser Content
markdownHeadingParser = do
  _ <- stringP "#"
  _ <- whitespaceP
  titleStr <- parseUntil (\c -> c == '\n' || c == '\r')
  _ <- whitespaceP
  content <- many markdownContentParser
  return $ Section (Just titleStr) content

markdownCodeBlockParser :: Parser Content
markdownCodeBlockParser = do
  _ <- stringP "```"
  lang <- parseUntil (\c -> c == '\n' || c == '\r')
  _ <- whitespaceP
  code <- parseUntil (== '`')
  _ <- stringP "```"
  _ <- whitespaceP
  return $ CodeBlock (if null lang then Nothing else Just lang) code

markdownListParser :: Parser Content
markdownListParser = do
  items <- many markdownListItemParser
  return $ List items

markdownListItemParser :: Parser Content
markdownListItemParser = do
  _ <- stringP "- "
  content <- parseUntil (\c -> c == '\n' || c == '\r')
  _ <- whitespaceP
  return $ Item content