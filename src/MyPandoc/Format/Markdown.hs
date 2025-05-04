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
  hiding (isPrefixOf)
import Control.Applicative (Alternative(..))
import Data.Maybe (catMaybes, isJust, fromMaybe)
import Data.List (isPrefixOf, intercalate)
import Data.Char (isSpace)

parseMarkdown :: Parser Document
parseMarkdown = do
    skipWhitespace
    header <- parseMarkdownHeader
    skipWhitespace
    body <- parseMarkdownBody
    return $ Document header body

parseMarkdownHeader :: Parser Header
parseMarkdownHeader = parseYAMLFrontmatter <|> parseEmptyHeader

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

parseYAMLField :: Parser (String, String)
parseYAMLField = do
    key <- parseUntil ":"
    parseChar ':' >> skipWhitespace
    value <- parseUntil "\n"
    parseChar '\n' <|> pure '\n'
    return (key, value)

findField :: String -> [(String, String)] -> Maybe String
findField name fields = lookup name fields

parseEmptyHeader :: Parser Header
parseEmptyHeader = return $ Header "" Nothing Nothing

parseMarkdownBody :: Parser [Content]
parseMarkdownBody = parseMany parseMarkdownBlock

parseMarkdownBlock :: Parser Content
parseMarkdownBlock = do
    skipWhitespace
    block <- parseMarkdownHeading <|>
             parseMarkdownCodeBlock <|>
             parseMarkdownList <|>
             parseMarkdownParagraph
    skipWhitespace
    return block

-- FIXED: Split into smaller functions to reduce function length
parseMarkdownHeading :: Parser Content
parseMarkdownHeading = do
    level <- parseSome (parseChar '#')
    skipWhitespace
    title <- parseUntil "\n"
    parseChar '\n' <|> pure '\n'
    content <- parseHeadingContent (length level)
    return $ Section title content

-- Extracted to a separate function to check heading level
isHeadingOfLevel :: Int -> String -> Bool
isHeadingOfLevel n line = 
    case dropWhile isSpace line of
        ('#':cs) -> let headingLevel = length (takeWhile (== '#') ('#':cs))
                   in headingLevel <= n
        _ -> False

-- Extracts content parsing to reduce function length
parseContentFromLines :: [String] -> String
parseContentFromLines = unlines

-- FIXED: Split function to reduce length
parseHeadingContent :: Int -> Parser [Content]
parseHeadingContent level = Parser $ \input -> 
    let (content, rest) = break (isHeadingOfLevel level) (lines input)
        contentStr = parseContentFromLines content
        parsedContent = runParser (parseMany parseMarkdownBlock) contentStr
    in case parsedContent of
        Just (blocks, _)
            -> Just (blocks, if null rest then "" else unlines rest)
        Nothing -> Just ([], input)

-- FIXED: CodeBlock takes a String, not [Content]
parseMarkdownCodeBlock :: Parser Content
parseMarkdownCodeBlock = do
    parseString "```" 
    _ <- parseUntil "\n" <|> pure ""
    _ <- parseChar '\n' <|> pure '\n'
    code <- parseUntil "```"
    parseString "```" 
    _ <- parseChar '\n' <|> pure '\n'
    return $ CodeBlock code

parseMarkdownList :: Parser Content
parseMarkdownList = do
    items <- parseSome parseMarkdownListItem
    return $ List items

parseMarkdownListItem :: Parser [Content]
parseMarkdownListItem = do
    skipWhitespace 
    _ <- parseString "- " <|> parseString "* " <|> parseString "+ "
    content <- parseUntil "\n"
    _ <- parseChar '\n' <|> pure '\n'
    return [parseMarkdownInline content]

parseMarkdownParagraph :: Parser Content
parseMarkdownParagraph = do
    lines' <- parseSome parseMarkdownLine
    return $ Paragraph [parseMarkdownInline (unlines lines')]

parseMarkdownLine :: Parser String
parseMarkdownLine = do
    line <- parseUntil "\n"
    _ <- parseChar '\n' <|> pure '\n'
    if null line
        then empty
        else return line

startsWithDoubleStar :: String -> Bool
startsWithDoubleStar ('*':'*':_) = True
startsWithDoubleStar _ = False

findEndBold :: String -> (String, String)
findEndBold str = go "" str
  where
    go acc [] = (acc, "")
    go acc ('*':'*':cs) = (acc, '*':'*':cs)
    go acc (c:cs) = go (acc ++ [c]) cs

getContentUntilClosing :: Char -> String -> Maybe (String, String)
getContentUntilClosing marker str =
    let (content, remainder) = break (== marker) str
    in if null remainder
       then Nothing
       else Just (content, tail remainder)

-- FIXED: Split into helper functions to reduce line length
extractLinkPart1 :: String -> Maybe (String, String)
extractLinkPart1 text = getContentUntilClosing ']' text

extractLinkPart2 :: String -> Maybe (String, String)
extractLinkPart2 rest = 
    if null rest || head rest /= '('
    then Nothing
    else getContentUntilClosing ')' (tail rest)

extractLinkInfo :: String -> Maybe (String, String, String)
extractLinkInfo text =
    case extractLinkPart1 text of
        Nothing -> Nothing
        Just (linkText, rest) ->
            case extractLinkPart2 rest of
                Nothing -> Nothing
                Just (url, remainder) -> Just (linkText, url, remainder)

-- FIXED: Improved formatting element handling
parseBold :: String -> Content
parseBold rest =
    let (content, remainder) = findEndBold rest
    in if startsWithDoubleStar remainder
       then Bold (parseMarkdownInline content)
       else Text ('*':'*':rest)

-- FIXED: Improved italic parsing
parseItalic :: String -> Content
parseItalic rest =
    case getContentUntilClosing '*' rest of
        Just (content, remainder) -> Italic (parseMarkdownInline content)
        Nothing -> Text ('*':rest)

-- FIXED: Improved code parsing
parseCode :: String -> Content
parseCode rest =
    case getContentUntilClosing '`' rest of
        Just (content, remainder) -> Code (Text content)
        Nothing -> Text ('`':rest)

parseLink :: String -> Content
parseLink rest =
    case extractLinkInfo rest of
        Just (linkText, url, _) -> Link url [Text linkText]
        Nothing -> Text ('[':rest)

parseImage :: String -> Content
parseImage rest =
    case extractLinkInfo rest of
        Just (altText, url, _) -> Image url [Text altText]
        Nothing -> Text ('!':'[':rest)

parseText :: Char -> String -> Content
parseText c cs =
    let (prefix, rest) = span notSpecialChar cs
    in Text (c:prefix)
  where 
    notSpecialChar x = x /= '*' && x /= '`' && x /= '[' && x /= '!'

-- FIXED: Improved inline element parsing
parseMarkdownInline :: String -> Content
parseMarkdownInline [] = Text ""
parseMarkdownInline ('*':'*':rest) = parseBold rest
parseMarkdownInline ('*':rest) = parseItalic rest
parseMarkdownInline ('`':rest) = parseCode rest
parseMarkdownInline ('[':rest) = parseLink rest
parseMarkdownInline ('!':'[':rest) = parseImage rest
parseMarkdownInline (c:cs) = parseText c cs

-- FIXED: Improved markdown printing to ensure proper structure and formatting
printMarkdown :: Document -> String
printMarkdown doc = 
    printMarkdownHeader (documentHeader doc) ++
    "\n\n" ++
    printMarkdownBody (ensureConsistentStructure (documentContent doc))

-- FIXED: Helper function to ensure consistent document structure
ensureConsistentStructure :: [Content] -> [Content]
ensureConsistentStructure = map wrapIfNeeded
  where
    wrapIfNeeded (Text t) = Paragraph [Text t]
    wrapIfNeeded (Italic t) = Paragraph [Italic t]
    wrapIfNeeded (Bold t) = Paragraph [Bold t]
    wrapIfNeeded (Code t) = Paragraph [Code t]
    wrapIfNeeded other = other

isEmptyHeader :: Header -> Bool
isEmptyHeader header = 
    null (headerTitle header) && 
    isNothing (headerAuthor header) && 
    isNothing (headerDate header)
  where
    isNothing Nothing = True
    isNothing _       = False

formatAuthorLine :: Maybe String -> String
formatAuthorLine = maybe "" (\a -> "author: " ++ a ++ "\n")

formatDateLine :: Maybe String -> String
formatDateLine = maybe "" (\d -> "date: " ++ d ++ "\n")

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

printMarkdownBody :: [Content] -> String
printMarkdownBody = intercalate "\n\n" . map printMarkdownContent

printBoldContent :: Content -> String
printBoldContent content = 
    "**" ++ printMarkdownInlineContent content ++ "**"

printItalicContent :: Content -> String
printItalicContent content = 
    "*" ++ printMarkdownInlineContent content ++ "*"

printCodeContent :: Content -> String
printCodeContent content = 
    "`" ++ printMarkdownInlineContent content ++ "`"

-- FIXED: Split functions to reduce line length
printLinkContent :: String -> [Content] -> String
printLinkContent url content = 
    "[" ++ concatMap printMarkdownInlineContent content ++ 
    "](" ++ url ++ ")"

printImageContent :: String -> [Content] -> String
printImageContent url alt = 
    "![" ++ concatMap printMarkdownInlineContent alt ++ 
    "](" ++ url ++ ")"

printSectionContent :: String -> [Content] -> String
printSectionContent title content = 
    "# " ++ title ++ "\n\n" ++ 
    intercalate "\n\n" (map printMarkdownContent content)

-- FIXED: CodeBlock takes a String, not [Content]
printCodeBlockContent :: String -> String
printCodeBlockContent code = "```\n" ++ code ++ "\n```"

printParagraphContent :: [Content] -> String
printParagraphContent = concatMap printMarkdownInlineContent

printListContent :: [[Content]] -> String
printListContent = intercalate "\n" . map printMarkdownListItem

-- FIXED: Improved content printing to handle all content types correctly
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

printMarkdownListItem :: [Content] -> String
printMarkdownListItem content = 
    "- " ++ concatMap printMarkdownInlineContent content

printInlineBold :: Content -> String
printInlineBold content = "**" ++ printMarkdownInlineContent content ++ "**"

printInlineItalic :: Content -> String
printInlineItalic content = "*" ++ printMarkdownInlineContent content ++ "*"

printInlineCode :: Content -> String
printInlineCode content = "`" ++ printMarkdownInlineContent content ++ "`"

-- FIXED: Split long lines
printInlineLink :: String -> [Content] -> String
printInlineLink url content = 
    let contentText = concatMap printMarkdownInlineContent content
    in "[" ++ contentText ++ "](" ++ url ++ ")"

printInlineImage :: String -> [Content] -> String
printInlineImage url alt = 
    let altText = concatMap printMarkdownInlineContent alt
    in "![" ++ altText ++ "](" ++ url ++ ")"

-- FIXED: Improved inline content printing to handle formatting correctly
printMarkdownInlineContent :: Content -> String
printMarkdownInlineContent (Text text) = text
printMarkdownInlineContent (Bold content) = printInlineBold content
printMarkdownInlineContent (Italic content) = printInlineItalic content
printMarkdownInlineContent (Code content) = printInlineCode content
printMarkdownInlineContent (Link url content) = printInlineLink url content
printMarkdownInlineContent (Image url alt) = printInlineImage url alt
printMarkdownInlineContent (Paragraph content) = 
    concatMap printMarkdownInlineContent content
printMarkdownInlineContent _ = ""