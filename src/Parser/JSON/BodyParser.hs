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

-- Parser pour le corps du document JSON
jsonBodyParser :: Parser [Content]
jsonBodyParser = do
  _ <- afterAttr ["["]
  content <- jsonContentListParser
  _ <- afterAttr ["]"]
  return content

-- Parser pour une liste d'éléments de contenu
jsonContentListParser :: Parser [Content]
jsonContentListParser = jsonContentParser `sepBy`
  (whitespaceP *> charP ',' <* whitespaceP)

-- Parser pour le contenu JSON
jsonContentParser :: Parser Content
jsonContentParser = jsonArrayContent <|> jsonStringContent <|> jsonObjectContent

-- Parser pour un tableau d'éléments de contenu mixte (texte + formatage)
jsonArrayContent :: Parser Content
jsonArrayContent = do
  _ <- afterAttr ["["]
  elements <- jsonMixedElementParser `sepBy` (whitespaceP *> charP ',' <* whitespaceP)
  _ <- afterAttr ["]"]
  return $ Paragraph (concatMap contentToString elements)

-- Parser pour les éléments mixtes dans un tableau
jsonMixedElementParser :: Parser Content
jsonMixedElementParser = jsonStringContent <|> jsonFormattingObject

-- Parser pour les objets de formatage (bold, italic, code)
jsonFormattingObject :: Parser Content
jsonFormattingObject = do
  _ <- charP '{' <* whitespaceP
  formatType <- stringP "\"bold\"" <|> stringP "\"italic\"" <|> stringP "\"code\""
  _ <- whitespaceP <* charP ':' <* whitespaceP
  _ <- charP '"'
  content <- parseUntil (== '"')
  _ <- charP '"' <* whitespaceP <* charP '}'
  case formatType of
    "\"bold\"" -> return $ Bold content
    "\"italic\"" -> return $ Italic content
    "\"code\"" -> return $ InlineCode content
    _ -> return $ Paragraph content  -- Fallback

-- Fonction pour convertir Content en String pour la concaténation
contentToString :: Content -> String
contentToString (Paragraph text) = text
contentToString (Bold text) = "**" ++ text ++ "**"  -- Markdown style
contentToString (Italic text) = "*" ++ text ++ "*"
contentToString (InlineCode text) = "`" ++ text ++ "`"
contentToString _ = ""  -- Fallback pour les autres types

-- Parser pour le contenu de type chaîne de caractères
jsonStringContent :: Parser Content
jsonStringContent = do
  _ <- charP '"'
  content <- parseUntil (== '"')
  _ <- charP '"'
  return $ Paragraph content

-- Parser pour le contenu de type objet
jsonObjectContent :: Parser Content
jsonObjectContent = jsonSectionParser <|> jsonCodeBlockParser <|>
  jsonListParser

-- Parser pour le contenu de type section
jsonSectionContentParser :: Parser [Content]
jsonSectionContentParser = do
  _ <- afterAttr ["\"content\"", ":"]
  jsonBodyParser

-- Parser pour le titre de la section
jsonSectionParser :: Parser Content
jsonSectionParser = do
  _ <- afterAttr ["\"section\"", ":"] <* whitespaceP <* charP '{' <* whitespaceP
  titleStr <- jsonTitleParser
  content <- jsonSectionContentParser
  _ <- whitespaceP *> charP '}' <* whitespaceP
  return $ Section (Just titleStr) content

-- Parser pour le contenu de type codeblock
jsonCodeBlockLanguageParser :: Parser String
jsonCodeBlockLanguageParser = do
  _ <- afterAttr ["\"language\"", "\""]
  lang <- parseUntil (== '"')
  _ <- charP '"'
  return lang

-- Parser pour le contenu de type codeblock
jsonCodeBlockContentParser :: Parser String
jsonCodeBlockContentParser = do
  _ <- afterAttr ["\"code\"", "\""]
  code <- parseUntil (== '"')
  _ <- charP '"'
  return code

-- Parser pour le contenu de type codeblock
jsonCodeBlockParser :: Parser Content
jsonCodeBlockParser = do
  _ <- afterAttr ["\"codeblock\"", ":"] <* whitespaceP <* charP '{' <* whitespaceP
  lang <- jsonCodeBlockLanguageParser
  code <- jsonCodeBlockContentParser
  _ <- whitespaceP *> charP '}' <* whitespaceP
  return $ CodeBlock (Just lang) code

-- Parser pour le contenu de type liste
jsonListParser :: Parser Content
jsonListParser = do
  _ <- afterAttr ["\"list\"", ":"] <* whitespaceP <* charP '[' <* whitespaceP
  items <- jsonListItemsParser
  _ <- whitespaceP *> charP ']' <* whitespaceP
  return $ List items

-- Parser pour les éléments de la liste
jsonListItemsParser :: Parser [Content]
jsonListItemsParser = jsonListItemParser `sepBy` (whitespaceP *> charP ',' <*
  whitespaceP)

-- Parser pour un élément de la liste
jsonListItemParser :: Parser Content
jsonListItemParser = do
  _ <- charP '"'
  content <- parseUntil (== '"')
  _ <- charP '"'
  return $ Item content