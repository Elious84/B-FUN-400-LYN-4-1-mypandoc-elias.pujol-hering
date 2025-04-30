{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Formatter
-}

module Formatter (
  formatXML,
  formatJSON,
  formatMarkdown
) where

import Document
import Data.Maybe (fromMaybe)

formatXML :: Document -> String
formatXML (Document header body) =
  "<document>\n" ++
  formatXMLHeader header ++
  "  <body>\n" ++
  concatMap formatXMLContent body ++
  "  </body>\n" ++
  "</document>"

formatXMLHeader :: Header -> String
formatXMLHeader (Header titleVal authorVal dateVal) =
  "  <header title=\"" ++ titleVal ++ "\"" ++
  maybe "" (\a -> " author=\"" ++ a ++ "\"") authorVal ++
  maybe "" (\d -> " date=\"" ++ d ++ "\"") dateVal ++
  "></header>\n"

formatXMLContent :: Content -> String
formatXMLContent (Paragraph text) =
  "    <paragraph>" ++ text ++ "</paragraph>\n"
formatXMLContent (Section titleVal contents) =
  "    <section" ++
  maybe "" (\t -> " title=\"" ++ t ++ "\"") titleVal ++
  ">\n" ++
  concatMap (indent 6 . formatXMLContent) contents ++
  "    </section>\n"
formatXMLContent (CodeBlock lang code) =
  "    <codeblock" ++
  maybe "" (\l -> " language=\"" ++ l ++ "\"") lang ++
  ">" ++ code ++ "</codeblock>\n"
formatXMLContent (List items) =
  "    <list>\n" ++
  concatMap formatXMLListItem items ++
  "    </list>\n"
formatXMLContent (Item text) =
  "    <item>" ++ text ++ "</item>\n"

formatXMLListItem :: Content -> String
formatXMLListItem (Item text) =
  "      <item>" ++ text ++ "</item>\n"
formatXMLListItem _ =
  "      <item>Invalid item</item>\n"

formatJSON :: Document -> String
formatJSON (Document header body) =
  "{\n" ++
  "  \"header\": " ++ formatJSONHeader header ++ ",\n" ++
  "  \"body\": " ++ formatJSONBody body ++ "\n" ++
  "}"

formatJSONHeader :: Header -> String
formatJSONHeader (Header titleVal authorVal dateVal) =
  "{\n" ++
  "    \"title\": \"" ++ titleVal ++ "\"" ++
  maybe "" (\a -> ",\n    \"author\": \"" ++ a ++ "\"") authorVal ++
  maybe "" (\d -> ",\n    \"date\": \"" ++ d ++ "\"") dateVal ++
  "\n  }"

formatJSONBody :: [Content] -> String
formatJSONBody contents =
  "[\n" ++
  intercalateCommas (map (indent 4 . formatJSONContent) contents) ++
  "\n  ]"

formatJSONContent :: Content -> String
formatJSONContent (Paragraph text) =
  "\"" ++ text ++ "\""
formatJSONContent (Section titleVal contents) =
  "{\n" ++
  "  \"section\": {\n" ++
  "    \"title\": \"" ++ fromMaybe "" titleVal ++ "\",\n" ++
  "    \"content\": " ++ formatJSONBody contents ++ "\n" ++
  "  }\n" ++
  "}"
formatJSONContent (CodeBlock lang code) =
  "{\n" ++
  "  \"codeblock\": {\n" ++
  "    \"language\": \"" ++ fromMaybe "" lang ++ "\",\n" ++
  "    \"code\": \"" ++ code ++ "\"\n" ++
  "  }\n" ++
  "}"
formatJSONContent (List items) =
  "{\n" ++
  "  \"list\": [\n" ++
  intercalateCommas (map (indent 4 . formatJSONListItem) items) ++
  "\n  ]\n" ++
  "}"
formatJSONContent (Item text) =
  "\"" ++ text ++ "\""

formatJSONListItem :: Content -> String
formatJSONListItem (Item text) =
  "\"" ++ text ++ "\""
formatJSONListItem _ =
  "\"Invalid item\""

formatMarkdown :: Document -> String
formatMarkdown (Document header body) =
  "---\n" ++
  formatMarkdownHeader header ++
  "---\n\n" ++
  concatMap formatMarkdownContent body

formatMarkdownHeader :: Header -> String
formatMarkdownHeader (Header titleVal authorVal dateVal) =
  "title: " ++ titleVal ++ "\n" ++
  maybe "" (\a -> "author: " ++ a ++ "\n") authorVal ++
  maybe "" (\d -> "date: " ++ d ++ "\n") dateVal

formatMarkdownContent :: Content -> String
formatMarkdownContent (Paragraph text) =
  text ++ "\n\n"
formatMarkdownContent (Section titleVal contents) =
  "# " ++ fromMaybe "" titleVal ++ "\n\n" ++
  concatMap formatMarkdownContent contents
formatMarkdownContent (CodeBlock lang code) =
  "```" ++ fromMaybe "" lang ++ "\n" ++
  code ++
  "```\n\n"
formatMarkdownContent (List items) =
  concatMap formatMarkdownListItem items ++ "\n"
formatMarkdownContent (Item text) =
  "- " ++ text ++ "\n"

formatMarkdownListItem :: Content -> String
formatMarkdownListItem (Item text) =
  "- " ++ text ++ "\n"
formatMarkdownListItem _ =
  "- Invalid item\n"

indent :: Int -> String -> String
indent n str = unlines $ map (replicate n ' ' ++) (lines str)

intercalateCommas :: [String] -> String
intercalateCommas [] = ""
intercalateCommas [x] = x
intercalateCommas (x:xs) = x ++ ",\n" ++ intercalateCommas xs