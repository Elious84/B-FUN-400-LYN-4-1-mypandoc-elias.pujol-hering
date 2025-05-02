{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- JSON
-}

module Parser.JSON.JSON (
  parseJSON,
  jsonDocumentParser
) where

import Parser.Types
import Parser.Basic
import Parser.JSON.HeaderParser
import Parser.JSON.BodyParser
import Document
import Debug.Trace (trace)
import Control.Applicative (many, (<|>))

parseJSON :: String -> IO Document
parseJSON input = case runParser jsonDocumentParser input of
  Just (doc, "") -> return doc
  Just (_, rest) -> fail $ "Parser did not consume entire input. Remaining: "
    ++ take 50 rest
  Nothing -> fail "JSON parsing failed"

jsonDocumentParser :: Parser Document
jsonDocumentParser = do
  header <- jsonHeaderParser
  _ <- afterAttr ["\"body\"", ":"]
  body <- jsonBodyParser
  _ <- afterAttr ["}"]
  return $ Document header body
