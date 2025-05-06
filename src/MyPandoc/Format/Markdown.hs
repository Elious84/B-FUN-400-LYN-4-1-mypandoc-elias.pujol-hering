{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Markdown
-}

module MyPandoc.Format.Markdown
    ( parseMarkdown
    , printMarkdown
    ) where

import MyPandoc.Document.Types
import MyPandoc.Parser.Types
import MyPandoc.Parser.Core
import MyPandoc.Parser.Combinator 
  hiding (isPrefixOf)
import Control.Applicative (Alternative(..))
import Data.List (intercalate)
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
    _ <- parseString "---" >> parseWhitespace
    fields <- parseMany parseYAMLField
    _ <- parseWhitespace >> parseString "---" >> parseWhitespace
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
    _ <- parseChar '\n' <|> pure '\n'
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

parseMarkdownHeading :: Parser Content
parseMarkdownHeading = do
    level <- parseSome (parseChar '#')
    skipWhitespace
    title <- parseUntil "\n"
    _ <- parseChar '\n' <|> pure '\n'
    content <- parseHeadingContent (length level)
    return $ Section title content

isHeadingOfLevel :: Int -> String -> Bool
isHeadingOfLevel n line = 
    case dropWhile isSpace line of
        ('#':cs) -> let headingLevel = length (takeWhile (== '#') ('#':cs))
                   in headingLevel <= n
        _ -> False

parseContentFromLines :: [String] -> String
parseContentFromLines = unlines

parseHeadingContent :: Int -> Parser [Content]
parseHeadingContent level = Parser $ \input -> 
    let (content, rest) = break (isHeadingOfLevel level) (lines input)
        contentStr = parseContentFromLines content
        parsedContent = runParser (parseMany parseMarkdownBlock) contentStr
    in case parsedContent of
        Just (blocks, _)
            -> Just (blocks, if null rest then "" else unlines rest)
        Nothing -> Just ([], input)

parseMarkdownCodeBlock :: Parser Content
parseMarkdownCodeBlock = do
    _ <- parseString "```" 
    _ <- parseUntil "\n" <|> pure ""
    _ <- parseChar '\n' <|> pure '\n'
    code <- parseUntil "```"
    _ <- parseString "```" 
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
       else Just (content, drop 1 remainder)

extractLinkPart1 :: String -> Maybe (String, String)
extractLinkPart1 text = getContentUntilClosing ']' text

extractLinkPart2 :: String -> Maybe (String, String)
extractLinkPart2 rest = 
    if null rest || (not (null rest) && rest !! 0 /= '(')
    then Nothing
    else getContentUntilClosing ')' (drop 1 rest)

extractLinkInfo :: String -> Maybe (String, String, String)
extractLinkInfo text =
    case extractLinkPart1 text of
        Nothing -> Nothing
        Just (linkText, rest) ->
            case extractLinkPart2 rest of
                Nothing -> Nothing
                Just (url, remainder) -> Just (linkText, url, remainder)

parseBold :: String -> Content
parseBold rest =
    let (content, remainder) = findEndBold rest
    in if startsWithDoubleStar remainder
       then Bold (parseMarkdownInline content)
       else Text ('*':'*':rest)

parseItalic :: String -> Content
parseItalic rest =
    case getContentUntilClosing '*' rest of
        Just (content, _) -> Italic (parseMarkdownInline content)
        Nothing -> Text ('*':rest)

parseCode :: String -> Content
parseCode rest =
    case getContentUntilClosing '`' rest of
        Just (content, _) -> Code (Text content)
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
    let (prefix, _) = span notSpecialChar cs
    in Text (c:prefix)
  where 
    notSpecialChar x = x /= '*' && x /= '`' && x /= '[' && x /= '!'

parseMarkdownInline :: String -> Content
parseMarkdownInline [] = Text ""
parseMarkdownInline ('*':'*':rest) = parseBold rest
parseMarkdownInline ('*':rest) = parseItalic rest
parseMarkdownInline ('`':rest) = parseCode rest
parseMarkdownInline ('[':rest) = parseLink rest
parseMarkdownInline ('!':'[':rest) = parseImage rest
parseMarkdownInline (c:cs) = parseText c cs

printMarkdown :: Document -> String
printMarkdown doc = 
    printMarkdownHeader (documentHeader doc) ++
    "\n\n" ++
    printMarkdownBody (ensureConsistentStructure (documentContent doc))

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

printCodeBlockContent :: String -> String
printCodeBlockContent code = "```\n" ++ code ++ "\n```"

printParagraphContent :: [Content] -> String
printParagraphContent = concatMap printMarkdownInlineContent

printListContent :: [[Content]] -> String
printListContent = intercalate "\n" . map printMarkdownListItem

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

printInlineLink :: String -> [Content] -> String
printInlineLink url content = 
    let contentText = concatMap printMarkdownInlineContent content
    in "[" ++ contentText ++ "](" ++ url ++ ")"

printInlineImage :: String -> [Content] -> String
printInlineImage url alt = 
    let altText = concatMap printMarkdownInlineContent alt
    in "![" ++ altText ++ "](" ++ url ++ ")"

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