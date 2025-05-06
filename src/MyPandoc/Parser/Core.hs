{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Core
-}

module MyPandoc.Parser.Core (
    parseChar
  , parseAnyChar
  , parseString
  , parseWhitespace
  , parseUInt
  , parseInt
  , parseEscapeSequence
  , processStringContent
  , parseQuotedStringContent
  , parseQuotedString
  , parseWord
  , parseLine
  , skipWhitespace
  , parseToken
  , isXML
  , isJSON
  , isMarkdown
  , detectFormat
) where

import MyPandoc.Parser.Types
import MyPandoc.Parser.Combinator hiding (isPrefixOf)
import Control.Applicative ()
import Data.Char (isSpace)
import Data.List (isPrefixOf)

parseChar :: Char -> Parser Char
parseChar c = Parser $ \input -> case input of
    (x:xs) | x == c -> Just (c, xs)
    _ -> Nothing

parseAnyChar :: String -> Parser Char
parseAnyChar [] = Parser $ \_ -> Nothing
parseAnyChar (c:cs) = parseOr (parseChar c) (parseAnyChar cs)

parseString :: String -> Parser String
parseString str = Parser $ \input ->
    if take (length str) input == str
    then Just (str, drop (length str) input)
    else Nothing

parseWhitespace :: Parser String
parseWhitespace = parseMany (parseAnyChar " \t\n\r")

parseUInt :: Parser Int
parseUInt = Parser $ \input ->
    case runParser (parseSome (parseAnyChar ['0'..'9'])) input of
        Just (digits, rest) -> Just (read digits, rest)
        Nothing -> Nothing

parseInt :: Parser Int
parseInt = parseOr
    (parseAndWith (\_ n -> -n) (parseChar '-') parseUInt)
    parseUInt

parseEscapeSequence :: Char -> String
parseEscapeSequence '"' = "\""
parseEscapeSequence '\\' = "\\"
parseEscapeSequence 'n' = "\n"
parseEscapeSequence 'r' = "\r"
parseEscapeSequence 't' = "\t"
parseEscapeSequence 'b' = "\b"
parseEscapeSequence 'f' = "\f"
parseEscapeSequence c = [c]

processStringContent :: String -> String -> (String, String)
processStringContent acc [] = (acc, [])
processStringContent acc ('"':rest) = (acc, '"':rest)
processStringContent acc ('\\':c:rest) =
    processStringContent (acc ++ parseEscapeSequence c) rest
processStringContent acc (c:rest) =
    processStringContent (acc ++ [c]) rest

parseQuotedStringContent :: Parser String
parseQuotedStringContent = Parser $ \input ->
    let (result, rest) = processStringContent "" input
    in Just (result, rest)

parseQuotedString :: Parser String
parseQuotedString = do
    _ <- parseChar '"'
    content <- parseQuotedStringContent
    _ <- parseChar '"'
    return content

parseWord :: Parser String
parseWord = parseSome (Parser $ \input -> case input of
    (x:xs) | not (isSpace x) -> Just (x, xs)
    _ -> Nothing)

parseLine :: Parser String
parseLine = Parser $ \input ->
    let (line, rest) = break (== '\n') input
    in case rest of
        []      -> Just (line, [])
        (_:rs)  -> Just (line, rs)

skipWhitespace :: Parser ()
skipWhitespace = skipParser parseWhitespace

parseToken :: Parser String
parseToken = do
    token <- parseWord
    skipWhitespace
    return token

isXML :: String -> Bool
isXML txt = "<document>" `isPrefixOf` dropWhile isSpace txt

isJSON :: String -> Bool
isJSON txt = "{" `isPrefixOf` dropWhile isSpace txt

isMarkdown :: String -> Bool
isMarkdown txt = 
    let trimmed = dropWhile isSpace txt
    in any (`isPrefixOf` trimmed) ["---", "#", "*"]

detectFormat :: String -> Maybe String
detectFormat content
    | isXML content = Just "xml"
    | isJSON content = Just "json"
    | isMarkdown content = Just "markdown"
    | otherwise = Nothing