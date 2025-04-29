{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Basic
-}

module Parser.Basic where

import Data.Char
import Parser.Types
import Control.Applicative (many, (<|>))

charP :: Char -> Parser Char
charP c = Parser $ \input -> case input of
  (x:xs) | x == c -> Just (c, xs)
  _ -> Nothing

stringP :: String -> Parser String
stringP [] = pure []
stringP (c:cs) = (:) <$> charP c <*> stringP cs

anyCharP :: Parser Char
anyCharP = Parser $ \input -> case input of
  (x:xs) -> Just (x, xs)
  _ -> Nothing

satisfy :: (Char -> Bool) -> Parser Char
satisfy pred = Parser $ \input -> case input of
  (x:xs) | pred x -> Just (x, xs)
  _ -> Nothing

whitespaceP :: Parser String
whitespaceP = many (satisfy isSpace)
