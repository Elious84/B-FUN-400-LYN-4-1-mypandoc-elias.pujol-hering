{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- MyPandoc
-}
module MyPandoc
 ( module MyPandoc.Document.Types
 , module MyPandoc.Parser.Types
 , module MyPandoc.Parser.Core
 , module MyPandoc.Parser.Combinator
 , parseXML
 , printXML
 , parseJSON
 , printJSON
 , parseMarkdown
 , printMarkdown
 , convertDocument
 ) where
import MyPandoc.Document.Types
import MyPandoc.Parser.Types
import MyPandoc.Parser.Core
import MyPandoc.Parser.Combinator
import MyPandoc.Format.XML (parseXML, printXML)
import MyPandoc.Format.JSON (parseJSON, printJSON)
import MyPandoc.Format.Markdown (parseMarkdown, printMarkdown)
import Data.Char (toLower)

-- | Parse document based on input format
parseDocument :: String -> String -> Maybe (Document, String)
parseDocument input format = case map toLower format of
  "xml" -> runParser parseXML input
  "json" -> runParser parseJSON input
  "markdown" -> runParser parseMarkdown input
  _ -> Nothing

-- | Print document based on output format
printDocument :: Document -> String -> Maybe String
printDocument doc format = case map toLower format of
  "xml" -> Just $ printXML doc
  "json" -> Just $ printJSON doc
  "markdown" -> Just $ printMarkdown doc
  _ -> Nothing

-- | Convert a document from one format to another
convertDocument :: String -> String -> String -> Maybe String
convertDocument input inputFormat outputFormat = do
  (doc, _) <- parseDocument input inputFormat
  printDocument doc outputFormat

-- | Detect and convert a document (improved)
detectAndConvert :: String -> String -> Maybe String
detectAndConvert input outputFormat =
  case detectFormat input of
    Just inputFormat -> convertDocument input inputFormat outputFormat
    Nothing -> Nothing