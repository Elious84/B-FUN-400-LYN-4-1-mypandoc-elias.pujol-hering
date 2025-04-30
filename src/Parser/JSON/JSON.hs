{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- JSON
-}

module Parser.JSON.JSON (
  parseJSON,
  jsonDocumentParser
) where

import Parser.Types
import Parser.Basic
import Parser.JSON.HeaderParser
import Parser.JSON.BodyParser
import Document
import Debug.Trace (trace)
parseJSON :: String -> IO Document
parseJSON input = case runParser jsonDocumentParser input of
  Just (doc, "") -> return doc
  Just (_, rest) -> fail $ "Parser did not consume entire input. Remaining: "
    ++ take 50 rest
  Nothing -> fail "JSON parsing failed"

-- jsonDocumentParser :: Parser Document
-- jsonDocumentParser = do
--   header <- jsonHeaderParser
--   _ <- afterAttr ["\"body\"", ":"]
--   body <- jsonBodyParser
--   _ <- afterAttr ["}"]
--   return $ Document header body

jsonDocumentParser :: Parser Document
jsonDocumentParser = Parser $ \input -> do
  let headerResult = runParser jsonHeaderParser input
  case headerResult of
    Nothing -> 
      trace "Header parsing failed: returned Nothing" Nothing
    Just (header, rest) -> do
      trace ("After header, remaining: '" ++ take 100 rest ++ "'") $ return ()
      
      -- Consommer la virgule après le header
      let commaResult = runParser (whitespaceP *> charP ',' <* whitespaceP) rest
      case commaResult of
        Nothing -> trace "Failed to find comma after header" Nothing
        Just (_, afterComma) -> do
          
          -- Chercher explicitement l'attribut "body"
          let bodyAttrResult = runParser (stringP "\"body\"" *> whitespaceP *> charP ':' <* whitespaceP) afterComma
          case bodyAttrResult of
            Nothing -> trace "Failed to find \"body\":  marker" Nothing
            Just (_, afterBodyAttr) -> case runParser jsonBodyParser afterBodyAttr of
              Nothing -> trace "Body parsing failed" Nothing
              Just (body, afterBody) -> case runParser (whitespaceP *> charP '}') afterBody of
                Nothing -> trace "Failed at closing brace" Nothing
                Just (_, finalRest) -> Just (Document header body, finalRest)