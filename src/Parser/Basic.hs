{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Basic
-}

module Parser.Basic (
  charP,
  stringP,
  anyCharP,
  satisfy,
  whitespaceP,
  betweenString,
  afterAttr
) where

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
satisfy predicate = Parser $ \input -> case input of
  (x:xs) | predicate x -> Just (x, xs)
  _ -> Nothing

whitespaceP :: Parser String
whitespaceP = many (satisfy isSpace)

betweenString :: String -> String -> Parser String
betweenString _ [] = Parser $ \_ -> Nothing
betweenString start (endChar:restEnd) = do
  _ <- stringP start
  content <- many (satisfy (/= endChar))
  _ <- stringP (endChar:restEnd)
  return content

afterAttr :: [String] -> Parser String
afterAttr [] = pure ""
afterAttr prefixes = findAnywhere <|> (anyCharP *> afterAttr prefixes)
  where
    findAnywhere = do
      _ <- foldl (\acc p -> acc *> whitespaceP *> stringP p *> whitespaceP)
        (pure "") prefixes
      many (satisfy (/= '\n'))