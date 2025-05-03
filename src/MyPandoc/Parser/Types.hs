{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Types
-}

module MyPandoc.Parser.Types where

import Control.Applicative (Alternative(..))

-- | Parser type that takes a string and returns either Nothing or a result plus remaining input
newtype Parser a = Parser { runParser :: String -> Maybe (a, String) }

-- | Functor instance for Parser
instance Functor Parser where
    fmap f parser = Parser $ \input -> case runParser parser input of
        Just (result, rest) -> Just (f result, rest)
        Nothing             -> Nothing

-- | Applicative instance for Parser
instance Applicative Parser where
    pure a = Parser $ \input -> Just (a, input)
    
    pf <*> pa = Parser $ \input -> case runParser pf input of
        Just (f, rest) -> runParser (fmap f pa) rest
        Nothing        -> Nothing

-- | Alternative instance for Parser
instance Alternative Parser where
    empty = Parser $ \_ -> Nothing
    
    p1 <|> p2 = Parser $ \input -> case runParser p1 input of
        Just result -> Just result
        Nothing     -> runParser p2 input

-- | Monad instance for Parser
instance Monad Parser where
    return = pure
    
    p >>= f = Parser $ \input -> case runParser p input of
        Just (result, rest) -> runParser (f result) rest
        Nothing             -> Nothing