{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Types
-}

module MyPandoc.Parser.Types (
    Parser(..)
) where

import Control.Applicative (Alternative(..))

newtype Parser a = Parser { runParser :: String -> Maybe (a, String) }

instance Functor Parser where
    fmap f parser = Parser $ \input -> case runParser parser input of
        Just (result, rest) -> Just (f result, rest)
        Nothing             -> Nothing

instance Applicative Parser where
    pure a = Parser $ \input -> Just (a, input)
    pf <*> pa = Parser $ \input -> case runParser pf input of
        Just (f, rest) -> runParser (fmap f pa) rest
        Nothing        -> Nothing

instance Alternative Parser where
    empty = Parser $ \_ -> Nothing
    p1 <|> p2 = Parser $ \input -> case runParser p1 input of
        Just result -> Just result
        Nothing     -> runParser p2 input

instance Monad Parser where
    return = pure
    p >>= f = Parser $ \input -> case runParser p input of
        Just (result, rest) -> runParser (f result) rest
        Nothing             -> Nothing