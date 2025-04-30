{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Helpers
-}

module Parser.Helpers (
    sepBy,
    parseUntil
) where

import Parser.Types
import Parser.Basic
import Control.Applicative (many, (<|>))

sepBy :: Parser a -> Parser sep -> Parser [a]
sepBy p sep = ((:) <$> p <*> many (sep *> p)) <|> pure []

parseUntil :: (Char -> Bool) -> Parser String
parseUntil predicate = many (satisfy (not . predicate))