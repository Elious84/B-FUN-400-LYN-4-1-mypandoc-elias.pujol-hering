{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Types
-}

module Parser.Types (
  Parser(..)
) where
import Control.Applicative (Alternative(..), (<|>))

newtype Parser a = Parser { runParser :: String -> Maybe (a, String) }

instance Functor Parser where
  fmap f (Parser p) = Parser $ \input -> do
    (x, rest) <- p input
    return (f x, rest)

instance Applicative Parser where
  pure x = Parser $ \input -> Just (x, input)
  (Parser p1) <*> (Parser p2) = Parser $ \input -> do
    (f, rest1) <- p1 input
    (x, rest2) <- p2 rest1
    return (f x, rest2)

instance Alternative Parser where
  empty = Parser $ const Nothing
  (Parser p1) <|> (Parser p2) = Parser $ \input ->
    p1 input <|> p2 input

instance Monad Parser where
  (Parser p) >>= f = Parser $ \input -> do
    (x, rest) <- p input
    runParser (f x) rest