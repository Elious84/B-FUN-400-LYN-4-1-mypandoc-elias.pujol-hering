{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Core
-}

module MyPandoc.Parser.Core where

import MyPandoc.Parser.Types
import MyPandoc.Parser.Combinator hiding (isPrefixOf)
import Control.Applicative (Alternative(..))
import Data.Char (isDigit, isSpace)
import Data.List (isPrefixOf)

-- | Parse a specific character
parseChar :: Char -> Parser Char
parseChar c = Parser $ \input -> case input of
    (x:xs) | x == c -> Just (c, xs)
    _              -> Nothing

-- | Parse any character from a given string
parseAnyChar :: String -> Parser Char
parseAnyChar [] = Parser $ \_ -> Nothing
parseAnyChar (c:cs) = parseOr (parseChar c) (parseAnyChar cs)

-- | Parse a specific string
parseString :: String -> Parser String
parseString str = Parser $ \input ->
    if take (length str) input == str
    then Just (str, drop (length str) input)
    else Nothing

-- | Parse whitespace (space, tab, newline)
parseWhitespace :: Parser String
parseWhitespace = parseMany (parseAnyChar " \t\n\r")

-- | Parse an unsigned integer
parseUInt :: Parser Int
parseUInt = Parser $ \input -> 
    case runParser (parseSome (parseAnyChar ['0'..'9'])) input of
        Just (digits, rest) -> Just (read digits, rest)
        Nothing            -> Nothing

-- | Parse a signed integer
parseInt :: Parser Int
parseInt = parseOr
    (parseAndWith (\_ n -> -n) (parseChar '-') parseUInt)
    parseUInt

-- | Parse escape sequences in a quoted string
parseEscapeSequence :: Char -> String
parseEscapeSequence '"' = "\""
parseEscapeSequence '\\' = "\\"
parseEscapeSequence 'n' = "\n"
parseEscapeSequence 'r' = "\r"
parseEscapeSequence 't' = "\t"
parseEscapeSequence 'b' = "\b"
parseEscapeSequence 'f' = "\f"
parseEscapeSequence c = [c]  -- For any other character, just return it

-- | Process the content of a quoted string
processStringContent :: String -> String -> (String, String)
processStringContent acc [] = (acc, [])
processStringContent acc ('"':rest) = (acc, '"':rest)
processStringContent acc ('\\':c:rest) = 
    processStringContent (acc ++ parseEscapeSequence c) rest
processStringContent acc (c:rest) = 
    processStringContent (acc ++ [c]) rest

-- | Parse the content of a quoted string
parseQuotedStringContent :: Parser String
parseQuotedStringContent = Parser $ \input ->
    let (result, rest) = processStringContent "" input
    in Just (result, rest)

-- | Parse a quoted string (with escape handling)
parseQuotedString :: Parser String
parseQuotedString = do
    parseChar '"'
    content <- parseQuotedStringContent
    parseChar '"'
    return content

-- | Parse a word (sequence of non-whitespace characters)
parseWord :: Parser String
parseWord = parseSome (Parser $ \input -> case input of
    (x:xs) | not (isSpace x) -> Just (x, xs)
    _                       -> Nothing)

-- | Parse a line (until newline)
parseLine :: Parser String
parseLine = Parser $ \input ->
    let (line, rest) = break (== '\n') input
    in case rest of
        []      -> Just (line, [])
        (_:rs)  -> Just (line, rs)  -- Skip the newline

-- | Skip any whitespace
skipWhitespace :: Parser ()
skipWhitespace = skipParser parseWhitespace

-- | Parse a token (a word followed by optional whitespace)
parseToken :: Parser String
parseToken = do
    token <- parseWord
    skipWhitespace
    return token

-- | Check if text is XML format
isXML :: String -> Bool
isXML txt = "<document>" `isPrefixOf` dropWhile isSpace txt

-- | Check if text is JSON format
isJSON :: String -> Bool
isJSON txt = "{" `isPrefixOf` dropWhile isSpace txt

-- | Check if text is Markdown format
isMarkdown :: String -> Bool
isMarkdown txt = 
    let trimmed = dropWhile isSpace txt
    in any (`isPrefixOf` trimmed) ["---", "#", "*"]

-- | Detect the format of content
detectFormat :: String -> Maybe String
detectFormat content
    | isXML content = Just "xml"
    | isJSON content = Just "json"
    | isMarkdown content = Just "markdown"
    | otherwise = Nothing  -- Format couldn't be detected