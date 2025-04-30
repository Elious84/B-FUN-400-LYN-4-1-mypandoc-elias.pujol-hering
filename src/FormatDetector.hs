{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- FormatDetector
-}
module FormatDetector
  ( detectFormat
  , isXML
  , isJSON
  , isMarkdown
  ) where

import Data.Char (toLower)
import Data.List (isPrefixOf, isInfixOf)

detectFormat :: String -> String -> String
detectFormat ext content
    | ext' `elem` [".xml"] = "xml"
    | ext' `elem` [".json"] = "json"
    | ext' `elem` [".md", ".markdown"] = "markdown"
    | isXML content = "xml"
    | isJSON content = "json"
    | isMarkdown content = "markdown"
    | otherwise = "unknown"
    where ext' = map toLower ext

-- Converts ASCII codes to string for readability
-- asciiToString :: [Int] -> String
-- asciiToString = map toEnum

isXML :: String -> Bool
isXML str = isPrefixOf "<" str && 
            isInfixOf "<document>" str

isJSON :: String -> Bool
isJSON str = isPrefixOf "{" str && 
             (isInfixOf "\"header\"" str || 
              isInfixOf "\"body\"" str)

isMarkdown :: String -> Bool
isMarkdown str = isPrefixOf "---" str &&
                 isInfixOf "title:" str