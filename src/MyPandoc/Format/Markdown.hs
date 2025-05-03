{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Markdown
-}


module MyPandoc.Format.Markdown where

import MyPandoc.Document.Types
import MyPandoc.Parser.Types
import MyPandoc.Parser.Core
import MyPandoc.Parser.Combinator 
  hiding (isPrefixOf)  -- Masquer la version du module Combinator
import Control.Applicative (Alternative(..))
import Data.Maybe (catMaybes, isJust, fromMaybe)
import Data.List (isPrefixOf, intercalate)  -- Utiliser explicitement la version de Data.List
import Data.Char (isSpace)

-- | Parse Markdown document
parseMarkdown :: Parser Document
parseMarkdown = do
    skipWhitespace
    header <- parseMarkdownHeader
    skipWhitespace
    body <- parseMarkdownBody
    return $ Document header body

-- | Parse Markdown header (YAML frontmatter)
parseMarkdownHeader :: Parser Header
parseMarkdownHeader = parseYAMLFrontmatter <|> parseEmptyHeader

-- | Parse YAML frontmatter
parseYAMLFrontmatter :: Parser Header
parseYAMLFrontmatter = do
    parseString "---" >> parseWhitespace
    fields <- parseMany parseYAMLField
    parseWhitespace >> parseString "---" >> parseWhitespace
    let title = findField "title" fields
    let author = findField "author" fields
    let date = findField "date" fields
    case title of
        Just t  -> return $ Header t author date
        Nothing -> empty

-- | Parse YAML field
parseYAMLField :: Parser (String, String)
parseYAMLField = do
    key <- parseUntil ":"
    parseChar ':' >> skipWhitespace
    value <- parseUntil "\n"
    parseChar '\n' <|> pure '\n'
    return (key, value)

-- | Find a field in a list of fields
findField :: String -> [(String, String)] -> Maybe String
findField name fields = lookup name fields

-- | Parse empty header (use an empty title)
parseEmptyHeader :: Parser Header
parseEmptyHeader = return $ Header "" Nothing Nothing

-- | Parse Markdown body
parseMarkdownBody :: Parser [Content]
parseMarkdownBody = parseMany parseMarkdownBlock

-- | Parse Markdown block
parseMarkdownBlock :: Parser Content
parseMarkdownBlock = do
    skipWhitespace
    block <- parseMarkdownHeading <|>
             parseMarkdownCodeBlock <|>
             parseMarkdownList <|>
             parseMarkdownParagraph
    skipWhitespace
    return block

-- | Parse Markdown heading
parseMarkdownHeading :: Parser Content
parseMarkdownHeading = do
    level <- parseSome (parseChar '#')
    skipWhitespace
    title <- parseUntil "\n"
    parseChar '\n' <|> pure '\n'
    
    -- Convert headings to sections with appropriate nesting
    return $ Section title []

-- | Parse Markdown code block
parseMarkdownCodeBlock :: Parser Content
parseMarkdownCodeBlock = do
    parseString "```" 
    _ <- parseUntil "\n" <|> pure ""
    _ <- parseChar '\n' <|> pure '\n'
    code <- parseUntil "```"
    parseString "```" 
    _ <- parseChar '\n' <|> pure '\n'
    return $ CodeBlock code

-- | Parse Markdown list
parseMarkdownList :: Parser Content
parseMarkdownList = do
    items <- parseSome parseMarkdownListItem
    return $ List items

-- | Parse Markdown list item
parseMarkdownListItem :: Parser [Content]
parseMarkdownListItem = do
    skipWhitespace 
    _ <- parseString "- " <|> parseString "* " <|> parseString "+ "
    content <- parseUntil "\n"
    _ <- parseChar '\n' <|> pure '\n'
    return [parseMarkdownInline content]

-- | Parse Markdown paragraph
parseMarkdownParagraph :: Parser Content
parseMarkdownParagraph = do
    lines' <- parseSome parseMarkdownLine
    return $ Paragraph [parseMarkdownInline (unlines lines')]

-- | Parse Markdown line
parseMarkdownLine :: Parser String
parseMarkdownLine = do
    line <- parseUntil "\n"
    _ <- parseChar '\n' <|> pure '\n'
    if null line
        then empty
        else return line

-- | Check if a string starts with "**"
startsWithDoubleStar :: String -> Bool
startsWithDoubleStar ('*':'*':_) = True
startsWithDoubleStar _ = False

-- | Find end of bold text
findEndBold :: String -> (String, String)
findEndBold str = go "" str
  where
    go acc [] = (acc, "")
    go acc ('*':'*':cs) = (acc, '*':'*':cs)
    go acc (c:cs) = go (acc ++ [c]) cs

-- | Get text content until closing marker
getContentUntilClosing :: Char -> String -> Maybe (String, String)
getContentUntilClosing marker str =
    let (content, remainder) = break (== marker) str
    in if null remainder
       then Nothing
       else Just (content, tail remainder)

-- | Extract link text and URL from a markdown link
extractLinkInfo :: String -> Maybe (String, String, String)
extractLinkInfo text =
    case getContentUntilClosing ']' text of
        Nothing -> Nothing
        Just (linkText, rest) ->
            if null rest || head rest /= '('
            then Nothing
            else case getContentUntilClosing ')' (tail rest) of
                Nothing -> Nothing
                Just (url, remainder) -> Just (linkText, url, remainder)

-- | Parse bold text in markdown
parseBold :: String -> Content
parseBold rest =
    let (content, remainder) = findEndBold rest
    in if startsWithDoubleStar remainder
       then Bold (parseMarkdownInline content)
       else Text ('*':'*':rest)

-- | Parse italic text in markdown
parseItalic :: String -> Content
parseItalic rest =
    case getContentUntilClosing '*' rest of
        Just (content, _) -> Italic (parseMarkdownInline content)
        Nothing -> Text ('*':rest)

-- | Parse code in markdown
parseCode :: String -> Content
parseCode rest =
    case getContentUntilClosing '`' rest of
        Just (content, _) -> Code (Text content)
        Nothing -> Text ('`':rest)

-- | Parse link in markdown
parseLink :: String -> Content
parseLink rest =
    case extractLinkInfo rest of
        Just (linkText, url, _) -> Link url [Text linkText]
        Nothing -> Text ('[':rest)

-- | Parse image in markdown
parseImage :: String -> Content
parseImage rest =
    case extractLinkInfo rest of
        Just (altText, url, _) -> Image url [Text altText]
        Nothing -> Text ('!':'[':rest)

-- | Parse normal text in markdown
parseText :: Char -> String -> Content
parseText c cs =
    let (prefix, rest) = span notSpecialChar cs
    in Text (c:prefix)
  where 
    notSpecialChar x = x /= '*' && x /= '`' && x /= '[' && x /= '!'

-- | Parse Markdown inline content
parseMarkdownInline :: String -> Content
parseMarkdownInline [] = Text ""
parseMarkdownInline ('*':'*':rest) = parseBold rest
parseMarkdownInline ('*':rest) = parseItalic rest
parseMarkdownInline ('`':rest) = parseCode rest
parseMarkdownInline ('[':rest) = parseLink rest
parseMarkdownInline ('!':'[':rest) = parseImage rest
parseMarkdownInline (c:cs) = parseText c cs

-- | Print document as Markdown
printMarkdown :: Document -> String
printMarkdown doc = 
    printMarkdownHeader (documentHeader doc) ++
    "\n\n" ++
    printMarkdownBody (documentContent doc)

-- | Check if a header is empty
isEmptyHeader :: Header -> Bool
isEmptyHeader header = 
    null (headerTitle header) && 
    isNothing (headerAuthor header) && 
    isNothing (headerDate header)
  where
    isNothing Nothing = True
    isNothing _       = False

-- | Format author line for header
formatAuthorLine :: Maybe String -> String
formatAuthorLine = maybe "" (\a -> "author: " ++ a ++ "\n")

-- | Format date line for header
formatDateLine :: Maybe String -> String
formatDateLine = maybe "" (\d -> "date: " ++ d ++ "\n")

-- | Print header as Markdown (YAML frontmatter)
printMarkdownHeader :: Header -> String
printMarkdownHeader header
    | isEmptyHeader header = ""
    | otherwise = concat
        [ "---\n"
        , "title: ", headerTitle header, "\n"
        , formatAuthorLine (headerAuthor header)
        , formatDateLine (headerDate header)
        , "---"
        ]

-- | Print body as Markdown
printMarkdownBody :: [Content] -> String
printMarkdownBody = intercalate "\n\n" . map printMarkdownContent

-- | Print bold content
printBoldContent :: Content -> String
printBoldContent content = 
    "**" ++ printMarkdownInlineContent content ++ "**"

-- | Print italic content
printItalicContent :: Content -> String
printItalicContent content = 
    "*" ++ printMarkdownInlineContent content ++ "*"

-- | Print code content
printCodeContent :: Content -> String
printCodeContent content = 
    "`" ++ printMarkdownInlineContent content ++ "`"

-- | Print link content
printLinkContent :: String -> [Content] -> String
printLinkContent url = 
    \content -> "[" ++ 
    concatMap printMarkdownInlineContent content ++ 
    "](" ++ url ++ ")"

-- | Print image content
printImageContent :: String -> [Content] -> String
printImageContent url = 
    \alt -> "![" ++ 
    concatMap printMarkdownInlineContent alt ++ 
    "](" ++ url ++ ")"

-- | Print section content
printSectionContent :: String -> [Content] -> String
printSectionContent title content = 
    "# " ++ title ++ "\n\n" ++ 
    intercalate "\n\n" (map printMarkdownContent content)

-- | Print code block content
printCodeBlockContent :: String -> String
printCodeBlockContent code = "```\n" ++ code ++ "\n```"

-- | Print paragraph content
printParagraphContent :: [Content] -> String
printParagraphContent = concatMap printMarkdownInlineContent

-- | Print list content
printListContent :: [[Content]] -> String
printListContent = intercalate "\n" . map printMarkdownListItem

-- | Print content as Markdown
printMarkdownContent :: Content -> String
printMarkdownContent (Text text) = text
printMarkdownContent (Bold content) = printBoldContent content
printMarkdownContent (Italic content) = printItalicContent content
printMarkdownContent (Code content) = printCodeContent content
printMarkdownContent (Link url content) = printLinkContent url content
printMarkdownContent (Image url alt) = printImageContent url alt
printMarkdownContent (Paragraph content) = printParagraphContent content
printMarkdownContent (Section title content) = 
    printSectionContent title content
printMarkdownContent (CodeBlock code) = printCodeBlockContent code
printMarkdownContent (List items) = printListContent items

-- | Print list item as Markdown
printMarkdownListItem :: [Content] -> String
printMarkdownListItem content = 
    "- " ++ concatMap printMarkdownInlineContent content

-- | Print inline markup for bold text
printInlineBold :: Content -> String
printInlineBold content = "**" ++ printMarkdownInlineContent content ++ "**"

-- | Print inline markup for italic text
printInlineItalic :: Content -> String
printInlineItalic content = "*" ++ printMarkdownInlineContent content ++ "*"

-- | Print inline markup for code
printInlineCode :: Content -> String
printInlineCode content = "`" ++ printMarkdownInlineContent content ++ "`"

-- | Print inline link text with URL
printInlineLink :: String -> [Content] -> String
printInlineLink url content = 
    let contentText = concatMap printMarkdownInlineContent content
    in "[" ++ contentText ++ "](" ++ url ++ ")"

-- | Print inline image with alt text
printInlineImage :: String -> [Content] -> String
printInlineImage url alt = 
    let altText = concatMap printMarkdownInlineContent alt
    in "![" ++ altText ++ "](" ++ url ++ ")"

-- | Print inline content as Markdown
printMarkdownInlineContent :: Content -> String
printMarkdownInlineContent (Text text) = text
printMarkdownInlineContent (Bold content) = printInlineBold content
printMarkdownInlineContent (Italic content) = printInlineItalic content
printMarkdownInlineContent (Code content) = printInlineCode content
printMarkdownInlineContent (Link url content) = printInlineLink url content
printMarkdownInlineContent (Image url alt) = printInlineImage url alt
printMarkdownInlineContent _ = "" -- Other content types should not appear inline