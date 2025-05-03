{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Combinator
-}

module MyPandoc.Parser.Combinator where

import MyPandoc.Parser.Types
import Control.Applicative (Alternative(..))

-- | Try first parser, if it fails, try second parser
parseOr :: Parser a -> Parser a -> Parser a
parseOr p1 p2 = Parser $ \input -> case runParser p1 input of
    Just result -> Just result
    Nothing     -> runParser p2 input

-- | Apply first parser then second parser, returning a tuple of results
parseAnd :: Parser a -> Parser b -> Parser (a, b)
parseAnd p1 p2 = Parser $ \input -> case runParser p1 input of
    Just (result1, rest1) -> case runParser p2 rest1 of
        Just (result2, rest2) -> Just ((result1, result2), rest2)
        Nothing              -> Nothing
    Nothing               -> Nothing

-- | Like parseAnd but combines results with a function
parseAndWith :: (a -> b -> c) -> Parser a -> Parser b -> Parser c
parseAndWith f p1 p2 = Parser $ \input -> case runParser (parseAnd p1 p2) input of
    Just ((result1, result2), rest) -> Just (f result1 result2, rest)
    Nothing                        -> Nothing

-- | Try to apply a parser zero or more times
parseMany :: Parser a -> Parser [a]
parseMany p = Parser $ \input -> case runParser p input of
    Just (result, rest) -> case runParser (parseMany p) rest of
        Just (results, finalRest) -> Just (result:results, finalRest)
        Nothing                  -> Just ([result], rest)
    Nothing             -> Just ([], input)

-- | Try to apply a parser one or more times
parseSome :: Parser a -> Parser [a]
parseSome p = parseAndWith (:) p (parseMany p)

-- | Check if a string is a prefix of another
isPrefixOf :: String -> String -> Bool
isPrefixOf [] _ = True
isPrefixOf _ [] = False
isPrefixOf (x:xs) (y:ys) = x == y && isPrefixOf xs ys

-- | Find a prefix in a string
findPrefix :: String -> String -> Maybe (String, String)
findPrefix _ [] = Nothing
findPrefix end str@(x:xs)
    | end `isPrefixOf` str = Just ([], str)
    | otherwise = case findPrefix end xs of
        Just (p, s) -> Just (x:p, s)
        Nothing -> Nothing

-- | Parse until a specific string is encountered
parseUntil :: String -> Parser String
parseUntil end = Parser $ \input ->
    case findPrefix end input of
        Just (prefix, suffix) -> Just (prefix, suffix)
        Nothing -> Just (input, "")  -- End pattern not found, consume all input

-- | Parse optional element (returns Maybe)
parseOptional :: Parser a -> Parser (Maybe a)
parseOptional p = Parser $ \input -> case runParser p input of
    Just (result, rest) -> Just (Just result, rest)
    Nothing            -> Just (Nothing, input)

-- | Skip parser result
skipParser :: Parser a -> Parser ()
skipParser p = Parser $ \input -> case runParser p input of
    Just (_, rest) -> Just ((), rest)
    Nothing       -> Nothing

-- | Parse separated values (e.g., comma-separated)
parseSeparatedBy :: Parser a -> Parser sep -> Parser [a]
parseSeparatedBy p sep = parseFirstThenRest <|> pure []
  where
    parseFirstThenRest = parseAndWith
        (:) p (parseMany (parseAndWith (const id) sep p))