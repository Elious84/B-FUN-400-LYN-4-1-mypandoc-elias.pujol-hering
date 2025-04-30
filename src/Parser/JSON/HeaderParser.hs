{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- headerParser.hs
--}

module Parser.JSON.HeaderParser (
  jsonHeaderParser,
  jsonTitleParser,
  optionalJsonAuthorParser,
  optionalJsonDateParser
) where

import Parser.Types
import Parser.Basic
import Parser.Helpers
import Document
import Control.Applicative ((<|>))

jsonHeaderParser :: Parser Header
jsonHeaderParser = do
  _ <- afterAttr ["\"header\"", ":", "{"]
  titleStr <- jsonTitleParser
  authorStr <- optionalJsonAuthorParser
  dateStr <- optionalJsonDateParser
  _ <- afterAttr ["}"]
  return $ Header titleStr authorStr dateStr

jsonTitleParser :: Parser String
jsonTitleParser = do
  _ <- afterAttr ["\"title\"", ":", "\""]
  parseUntil (== '"')

optionalJsonAuthorParser :: Parser (Maybe String)
optionalJsonAuthorParser = (do
  _ <- afterAttr ["\"author\"", ":", "\""]
  authorStr <- parseUntil (== '"')
  _ <- charP '"'
  return $ Just authorStr) <|> pure Nothing

optionalJsonDateParser :: Parser (Maybe String)
optionalJsonDateParser = (do
  _ <- afterAttr ["\"date\"", ":", "\""]
  dateStr <- parseUntil (== '"')
  _ <- charP '"'
  return $ Just dateStr) <|> pure Nothing