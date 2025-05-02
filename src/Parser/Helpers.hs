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

-- Parse une liste d'éléments séparés par un séparateur
sepBy :: Parser a -> Parser sep -> Parser [a]
sepBy p sep = ((:) <$> p <*> many (sep *> p)) <|> pure []

-- Parse une chaîne de caractères jusqu'à ce qu'un prédicat soit satisfait
parseUntil :: (Char -> Bool) -> Parser String
parseUntil predicate = many (satisfy (not . predicate))