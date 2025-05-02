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

-- Parser pour l'en-tête du document JSON
jsonHeaderParser :: Parser Header
jsonHeaderParser = do
  _ <- afterAttr ["header"]
  titleStr <- jsonTitleParser
  authorStr <- optionalJsonAuthorParser
  dateStr <- optionalJsonDateParser
  _ <- afterAttr ["}"]
  return $ Header titleStr authorStr dateStr

-- Parser pour le titre du document JSON
jsonTitleParser :: Parser String
jsonTitleParser = afterAttr ["title"]

-- Parser pour l'auteur du document JSON
optionalJsonAuthorParser :: Parser (Maybe String)
optionalJsonAuthorParser = (do
  result <- afterAttr ["author"]
  return (Just result)
  ) <|> pure Nothing

-- Parser pour la date du document JSON
optionalJsonDateParser :: Parser (Maybe String)
optionalJsonDateParser = (do
  dateStr <- afterAttr ["date"]
  return $ Just dateStr) <|> pure Nothing