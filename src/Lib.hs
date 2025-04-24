-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Lib.hs
 --

type Parser a = String -> Maybe (a, String)

parseChar :: Char -> Parser Char
parseChar c (x:xs)
  | c == x = Just (c, xs)
  | otherwise = Nothing

parseAnyChar :: String -> Parser Char
parseAnyChar [] _ = Nothing
parseAnyChar (c:cs) (x:xs)
  | c == x = Just (c, xs)
  | otherwise = parseAnyChar cs (x:xs)

parseOr :: Parser a -> Parser a -> Parser a
parseOr p1 p2 input =
  case p1 input of
    Just (result, rest) -> Just (result, rest)
    Nothing -> p2 input

parseAnd :: Parser a -> Parser b -> Parser (a, b)
parseAnd p1 p2 input =
  case p1 input of
    Just (result1, rest1) ->
      case p2 rest1 of
        Just (result2, rest2) -> Just ((result1, result2), rest2)
        Nothing -> Nothing
    Nothing -> Nothing

parseAndWith :: (a -> b -> c) -> Parser a -> Parser b -> Parser c
parseAndWith f p1 p2 input =
  case p1 input of
    Just (result1, rest1) ->
      case p2 rest1 of
        Just (result2, rest2) -> Just (f result1 result2, rest2)
        Nothing -> Nothing
    Nothing -> Nothing