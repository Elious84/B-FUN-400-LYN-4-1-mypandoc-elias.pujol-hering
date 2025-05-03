{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- XML
-}


module MyPandoc.Format.XML where

import MyPandoc.Document.Types
import MyPandoc.Parser.Types
import Control.Applicative (Alternative(..))
import Data.Maybe (catMaybes, fromMaybe)
import Data.List (intercalate, isPrefixOf, isInfixOf)
import Data.Char (isSpace)

-- | Parse XML document
parseXML :: Parser Document
parseXML = Parser $ \input -> 
    case parseXMLDocumentStructured input of
        Just doc -> Just (doc, "")
        Nothing  -> Nothing

-- | Extract document content
extractDocumentContent :: String -> Maybe String
extractDocumentContent input =
    extractTagContent "<document>" "</document>" input

-- | Extract and process header content
extractHeaderContent :: String -> Maybe String
extractHeaderContent docContent =
    extractTagContent "<header" "</header>" docContent

-- | Extract and process body content
extractBodyContent :: String -> Maybe String
extractBodyContent docContent =
    extractTagContent "<body>" "</body>" docContent

-- | Create Header from title and optional elements
createHeader :: String -> Maybe String -> Maybe String -> Header
createHeader title authorContent dateContent =
    Header title authorContent dateContent

-- | Create document from parsed components
createDocument :: String 
               -> Maybe String 
               -> Maybe String 
               -> Maybe [Content] 
               -> Maybe Document
createDocument title authorContent dateContent parsedBody = 
    case parsedBody of
        Just body -> Just $ Document header body
            where header = createHeader title authorContent dateContent
        Nothing   -> Nothing

-- | Extract title attribute
extractTitleAttr :: String -> String
extractTitleAttr headerContent =
    let titleAttr = extractAttribute "title" headerContent
    in fromMaybe "Untitled Document" titleAttr

-- | Extract author content
extractAuthorContent :: String -> Maybe String
extractAuthorContent headerContent =
    extractTagContent "<author>" "</author>" headerContent

-- | Extract date content
extractDateContent :: String -> Maybe String
extractDateContent headerContent =
    extractTagContent "<date>" "</date>" headerContent

-- | Extract header information
extractHeaderInfo :: String -> (String, Maybe String, Maybe String)
extractHeaderInfo headerContent = 
    let title = extractTitleAttr headerContent
        authorContent = extractAuthorContent headerContent
        dateContent = extractDateContent headerContent
    in (title, authorContent, dateContent)

-- | Extract document parts
extractDocumentParts :: String -> Maybe (String, String, String)
extractDocumentParts input = do
    documentContent <- extractDocumentContent input
    headerContent <- extractHeaderContent documentContent
    bodyContent <- extractBodyContent documentContent
    return (headerContent, bodyContent, documentContent)

-- | Process header content
processHeaderContent :: String -> (String, Maybe String, Maybe String)
processHeaderContent headerContent =
    extractHeaderInfo headerContent

-- | Process body content
processBodyContent :: String -> Maybe [Content]
processBodyContent bodyContent =
    parseXMLBodyContent bodyContent

-- | Process body
processBody :: String -> Maybe [Content]
processBody = processBodyContent

-- | Get header title
getTitle :: (String, Maybe String, Maybe String) -> String
getTitle (title, _, _) = title

-- | Get author content
getAuthorContent :: (String, Maybe String, Maybe String) -> Maybe String
getAuthorContent (_, author, _) = author

-- | Get date content
getDateContent :: (String, Maybe String, Maybe String) -> Maybe String
getDateContent (_, _, date) = date

-- | Get body content from document parts
getBodyContent :: (String, String, String) -> String
getBodyContent (_, bodyContent, _) = bodyContent

-- | Get first component (title)
getFirstComponent :: (String, Maybe String, Maybe String) -> String
getFirstComponent (title, _, _) = title

-- | Get second component (author)
getSecondComponent :: (String, Maybe String, Maybe String) -> Maybe String
getSecondComponent (_, author, _) = author

-- | Get third component (date)
getThirdComponent :: (String, Maybe String, Maybe String) -> Maybe String
getThirdComponent (_, _, date) = date

-- | Parse header and extract components
parseHeaderAndExtract :: String -> (String, Maybe String, Maybe String)
parseHeaderAndExtract headerContent =
    processHeaderContent headerContent

-- | Extract document data from parts
extractDocumentData :: (String, String, String) -> 
                       (String, Maybe String, Maybe String, String)
extractDocumentData docParts =
    let headerData = extractHeaderData docParts
        components = getDocComponents headerData
        title = getFirstComponent components
        authorContent = getSecondComponent components
        dateContent = getThirdComponent components
        bodyContent = getBodyContent docParts
    in (title, authorContent, dateContent, bodyContent)

-- | Get document components from header data
getDocComponents :: (String, Maybe String, Maybe String) -> 
                   (String, Maybe String, Maybe String)
getDocComponents headerData = 
    ( getTitleFromData headerData
    , getAuthorFromData headerData
    , getDateFromData headerData
    )

-- | Get title from header data
getTitleFromData :: (String, Maybe String, Maybe String) -> String
getTitleFromData headerData = getTitle headerData

-- | Get author from header data
getAuthorFromData :: (String, Maybe String, Maybe String) -> Maybe String
getAuthorFromData headerData = getAuthorContent headerData

-- | Get date from header data
getDateFromData :: (String, Maybe String, Maybe String) -> Maybe String
getDateFromData headerData = getDateContent headerData

-- | Create document from extracted data
createDocFromData :: (String, Maybe String, Maybe String, String) -> Maybe Document
createDocFromData (title, authorContent, dateContent, bodyContent) =
    processBodyAndCreateDoc bodyContent title authorContent dateContent

-- | Process body and create document
processBodyAndCreateDoc :: String -> String -> Maybe String -> Maybe String -> 
                          Maybe Document
processBodyAndCreateDoc bodyContent title authorContent dateContent =
    let parsedBody = processBody bodyContent
    in case parsedBody of
        Just content -> createFinalDocument
            title authorContent dateContent content
        Nothing -> Nothing

-- | Create document from components
createFinalDocument :: String -> Maybe String -> Maybe String -> [Content] -> 
                      Maybe Document
createFinalDocument title authorContent dateContent parsedBody =
    Just $ Document 
        (createHeader title authorContent dateContent) 
        parsedBody

-- | Extract header data from document parts
extractHeaderData :: (String, String, String) -> (String, Maybe String, Maybe String)
extractHeaderData docParts =
    let parts = getProcessableParts docParts
        headerContent = getHeaderFromParts parts
    in parseHeaderAndExtract headerContent

-- | Extract document parts for processing
getProcessableParts :: (String, String, String) -> (String, String)
getProcessableParts (headerContent, bodyContent, _) = 
    (headerContent, bodyContent)

-- | Extract header content from document parts
getHeaderFromParts :: (String, String) -> String
getHeaderFromParts (headerContent, _) = headerContent

-- | Extract body content from document parts
getBodyFromParts :: (String, String) -> String
getBodyFromParts (_, bodyContent) = bodyContent

-- | A proper structured parser for XML documents
parseXMLDocumentStructured :: String -> Maybe Document
parseXMLDocumentStructured input = do
    -- Extract document parts
    docParts <- extractDocumentParts input
    
    -- Process and create document
    let documentData = extractDocumentData docParts
    createDocFromData documentData

-- | Parse the body content preserving structure
parseXMLBodyContent :: String -> Maybe [Content]
parseXMLBodyContent content = Just $ parseXMLElements content

-- | Extract paragraph content for element
extractParagraphContent :: String -> String
extractParagraphContent content =
    extractTagContent' "<paragraph>" "</paragraph>" content

-- | Get remaining content after paragraph
getRemainingAfterParagraph :: String -> String
getRemainingAfterParagraph content =
    dropToEndTag "</paragraph>" content

-- | Parse a paragraph element
parseParagraphElement :: String -> (Content, String)
parseParagraphElement content =
    let paraContent = extractParagraphContent content
        remaining = getRemainingAfterParagraph content
    in (Paragraph [parseXMLParagraphContent paraContent], remaining)

-- | Extract section attributes
extractSectionAttrs :: String -> String
extractSectionAttrs content = 
    let (sectionAttrs, _) = span (/= '>') (drop 8 content)
    in sectionAttrs

-- | Extract section title
extractSectionTitle :: String -> String
extractSectionTitle sectionAttrs =
    let titleAttr = extractAttribute' "title" sectionAttrs
    in fromMaybe "" titleAttr

-- | Extract section content
extractSectionContent :: String -> String
extractSectionContent content =
    extractTagContent' "<section" "</section>" content

-- | Get remaining content after section
getRemainingAfterSection :: String -> String
getRemainingAfterSection content =
    dropToEndTag "</section>" content

-- | Process section content
processSectionContent :: String -> String -> [Content]
processSectionContent sectionContent title =
    parseXMLElements (dropToTag ">" sectionContent)

-- | Parse a section element
parseSectionElement :: String -> (Content, String)
parseSectionElement content =
    let sectionAttrs = extractSectionAttrs content
        title = extractSectionTitle sectionAttrs
        sectionContent = extractSectionContent content
        innerContent = processSectionContent sectionContent title
        remaining = getRemainingAfterSection content
    in (Section title innerContent, remaining)

-- | Extract code block content
extractCodeBlockContent :: String -> String
extractCodeBlockContent content =
    extractTagContent' "<codeblock>" "</codeblock>" content

-- | Get remaining content after code block
getRemainingAfterCodeBlock :: String -> String
getRemainingAfterCodeBlock content =
    dropToEndTag "</codeblock>" content

-- | Parse a code block element
parseCodeBlockElement :: String -> (Content, String)
parseCodeBlockElement content =
    let codeContent = extractCodeBlockContent content
        remaining = getRemainingAfterCodeBlock content
    in (CodeBlock codeContent, remaining)

-- | Extract list content
extractListContent :: String -> String
extractListContent content =
    extractTagContent' "<list>" "</list>" content

-- | Get remaining content after list
getRemainingAfterList :: String -> String
getRemainingAfterList content =
    dropToEndTag "</list>" content

-- | Parse a list element
parseListElement :: String -> (Content, String)
parseListElement content =
    let listContent = extractListContent content
        remaining = getRemainingAfterList content
        listItems = parseXMLListItems listContent
    in (List listItems, remaining)

-- | Process text content
processTextContent :: String -> Maybe Content
processTextContent textContent =
    if all isSpace textContent
    then Nothing
    else Just (Text textContent)

-- | Get next tag end position
getNextTagEnd :: String -> String
getNextTagEnd content =
    dropToChar '>' content

-- | Process unknown tag
processUnknownTag :: String -> (Maybe Content, String)
processUnknownTag content =
    let nextTagEnd = getNextTagEnd content
        remaining = drop 1 nextTagEnd
    in (Nothing, remaining)

-- | Process end of body
processEndOfBody :: String -> (Maybe Content, String)
processEndOfBody _ = (Nothing, [])

-- | Find text content until next tag
findTextUntilNextTag :: String -> String
findTextUntilNextTag content =
    let nextTagStart = dropToChar '<' content
    in take (length content - length nextTagStart) content

-- | Process text node
processTextNode :: String -> (Maybe Content, String)
processTextNode content =
    let nextTagStart = dropToChar '<' content
        textContent = findTextUntilNextTag content
        maybeContent = processTextContent textContent
    in (maybeContent, nextTagStart)

-- | Parse unknown tag or text
parseUnknownOrText :: String -> (Maybe Content, String)
parseUnknownOrText content
    | isPrefixOf "<" content && not (isPrefixOf "</body>" content) =
        processUnknownTag content
    | isPrefixOf "</body>" content = 
        processEndOfBody content
    | otherwise =
        processTextNode content

-- | Process paragraph element
processParagraphElement :: String -> [Content] -> [Content]
processParagraphElement content _ =
    let (element, remaining) = parseParagraphElement content
    in element : parseXMLElements remaining

-- | Process section element
processSectionElement :: String -> [Content] -> [Content]
processSectionElement content _ =
    let (element, remaining) = parseSectionElement content
    in element : parseXMLElements remaining

-- | Process code block element
processCodeBlockElement :: String -> [Content] -> [Content]
processCodeBlockElement content _ =
    let (element, remaining) = parseCodeBlockElement content
    in element : parseXMLElements remaining

-- | Process list element
processListElement :: String -> [Content] -> [Content]
processListElement content _ =
    let (element, remaining) = parseListElement content
    in element : parseXMLElements remaining

-- | Process other elements
processOtherElements :: String -> [Content] -> [Content]
processOtherElements content _ =
    let (maybeElement, remaining) = parseUnknownOrText content
    in case maybeElement of
        Just element -> element : parseXMLElements remaining
        Nothing -> parseXMLElements remaining

-- | Element type enum
data ElementType = ParagraphType | SectionType 
                 | CodeBlockType | ListType | OtherType

-- | Determine element type
determineElementType :: String -> ElementType
determineElementType content
    | isPrefixOf "<paragraph>" content = ParagraphType
    | isPrefixOf "<section" content = SectionType
    | isPrefixOf "<codeblock>" content = CodeBlockType
    | isPrefixOf "<list>" content = ListType
    | otherwise = OtherType

-- | Process element based on its type
processElementByType :: ElementType -> String -> [Content] -> [Content]
processElementByType ParagraphType content _ = 
    processParagraphElement content []
processElementByType SectionType content _ = 
    processSectionElement content []
processElementByType CodeBlockType content _ = 
    processCodeBlockElement content []
processElementByType ListType content _ = 
    processListElement content []
processElementByType OtherType content _ = 
    processOtherElements content []

-- | Parse body elements recursively
parseXMLElements :: String -> [Content]
parseXMLElements "" = []
parseXMLElements content =
    let elementType = determineElementType content
    in processElementByType elementType content []

-- | Extract paragraph content for list item
extractListItemContent :: String -> String
extractListItemContent content =
    extractTagContent' "<paragraph>" "</paragraph>" content

-- | Get remaining content after list item
getRemainingAfterListItem :: String -> String
getRemainingAfterListItem content =
    dropToEndTag "</paragraph>" content

-- | Create parsed content from paragraph
createParsedContent :: String -> [[Content]]
createParsedContent paraContent =
    [[parseXMLParagraphContent paraContent]]

-- | Process paragraph item
processParagraphItem :: String -> [[Content]]
processParagraphItem content =
    let paraContent = extractListItemContent content
        remaining = getRemainingAfterListItem content
        parsedContent = createParsedContent paraContent
    in head parsedContent : parseXMLListItems remaining

-- | Find next paragraph
findNextParagraph :: String -> String
findNextParagraph content =
    dropUntilTag "<paragraph>" content

-- | Skip to next paragraph
skipToNextParagraph :: String -> [[Content]]
skipToNextParagraph content =
    let nextPara = findNextParagraph content
    in if null nextPara then [] else parseXMLListItems nextPara

-- | Parse list items
parseXMLListItems :: String -> [[Content]]
parseXMLListItems "" = []
parseXMLListItems content
    | isPrefixOf "<paragraph>" content =
        processParagraphItem content
    | otherwise =
        skipToNextParagraph content

-- | Extract bold content
extractBoldContent :: String -> String
extractBoldContent content =
    extractTagContent' "<bold>" "</bold>" content

-- | Parse bold content
parseBoldContent :: String -> Content
parseBoldContent content =
    let boldContent = extractBoldContent content
    in Bold (parseXMLParagraphContent boldContent)

-- | Extract italic content
extractItalicContent :: String -> String
extractItalicContent content =
    extractTagContent' "<italic>" "</italic>" content

-- | Parse italic content
parseItalicContent :: String -> Content
parseItalicContent content =
    let italicContent = extractItalicContent content
    in Italic (parseXMLParagraphContent italicContent)

-- | Extract code content
extractCodeContent :: String -> String
extractCodeContent content =
    extractTagContent' "<code>" "</code>" content

-- | Parse code content
parseCodeContent :: String -> Content
parseCodeContent content =
    let codeContent = extractCodeContent content
    in Code (parseXMLParagraphContent codeContent)

-- | Extract link attributes
extractLinkAttrs :: String -> String
extractLinkAttrs content =
    let (linkAttrs, _) = span (/= '>') (drop 5 content)
    in linkAttrs

-- | Get link URL
getLinkUrl :: String -> String
getLinkUrl linkAttrs =
    let urlAttr = extractAttribute' "url" linkAttrs
    in fromMaybe "" urlAttr

-- | Extract link text
extractLinkText :: String -> String
extractLinkText content =
    let linkText = extractTagContent' "<link" "</link>" content
    in dropToTag ">" linkText

-- | Parse link content
parseLinkContent :: String -> Content
parseLinkContent content =
    let linkAttrs = extractLinkAttrs content
        url = getLinkUrl linkAttrs
        linkContent = extractLinkText content
    in Link url [Text linkContent]

-- | Extract image attributes
extractImageAttrs :: String -> String
extractImageAttrs content =
    let (imageAttrs, _) = span (/= '>') (drop 6 content)
    in imageAttrs

-- | Get image URL
getImageUrl :: String -> String
getImageUrl imageAttrs =
    let urlAttr = extractAttribute' "url" imageAttrs
    in fromMaybe "" urlAttr

-- | Extract image alt text
extractImageAlt :: String -> String
extractImageAlt content =
    let imageAlt = extractTagContent' "<image" "</image>" content
    in dropToTag ">" imageAlt

-- | Parse image content
parseImageContent :: String -> Content
parseImageContent content =
    let imageAttrs = extractImageAttrs content
        url = getImageUrl imageAttrs
        altContent = extractImageAlt content
    in Image url [Text altContent]

-- | Create text node
createTextNode :: String -> Content
createTextNode textContent = Text textContent

-- | Create paragraph with text and content
createParagraphWithText :: String -> Content -> Content
createParagraphWithText textContent remainingContent =
    Paragraph [Text textContent, remainingContent]

-- | Process remaining text
processRemainingText :: String -> String -> Content
processRemainingText textContent remaining =
    if null remaining
    then createTextNode textContent
    else createParagraphWithText textContent 
         (parseXMLParagraphContent remaining)

-- | Prepare text content
prepareTextContent :: String -> (String, String)
prepareTextContent content =
    let nextTagIndex = findNextTag content
    in if nextTagIndex == -1
       then (content, "")
       else (take nextTagIndex content, drop nextTagIndex content)

-- | Parse text content
parseTextContent :: String -> Content
parseTextContent content =
    let (textContent, remaining) = prepareTextContent content
    in processRemainingText textContent remaining

-- | Handle unknown inline tag
handleUnknownInlineTag :: String -> Content
handleUnknownInlineTag _ = Text ""

-- | Content type enum
data ContentType = BoldType | ItalicType | CodeType 
                 | LinkType | ImageType 
                 | UnknownTagType | TextType

-- | Determine content type
determineContentType :: String -> ContentType
determineContentType content
    | isPrefixOf "<bold>" content = BoldType
    | isPrefixOf "<italic>" content = ItalicType
    | isPrefixOf "<code>" content = CodeType
    | isPrefixOf "<link" content = LinkType
    | isPrefixOf "<image" content = ImageType
    | isPrefixOf "<" content && not (isPrefixOf "</" content) = 
        UnknownTagType
    | otherwise = TextType

-- | Process content based on its type
processContentByType :: ContentType -> String -> Content
processContentByType BoldType content = parseBoldContent content
processContentByType ItalicType content = parseItalicContent content
processContentByType CodeType content = parseCodeContent content
processContentByType LinkType content = parseLinkContent content
processContentByType ImageType content = parseImageContent content
processContentByType UnknownTagType _ = handleUnknownInlineTag ""
processContentByType TextType content = parseTextContent content

-- | Parse paragraph content with inline formatting
parseXMLParagraphContent :: String -> Content
parseXMLParagraphContent content =
    let contentType = determineContentType content
    in processContentByType contentType content

-- | Find the next tag in content
findNextTag :: String -> Int
findNextTag = go 0
  where
    go idx [] = -1
    go idx (c:cs)
        | c == '<' = idx
        | otherwise = go (idx + 1) cs

-- | Handle first step of content extraction
handleFirstStep :: String -> String -> Maybe String
handleFirstStep open str =
    case dropToTag open str of
        "" -> Nothing
        rest -> Just rest

-- | Extract content between tags (improved for nested tags)
extractTagContent :: String -> String -> String -> Maybe String
extractTagContent open close str = 
    case handleFirstStep open str of
        Nothing -> Nothing
        Just rest -> Just $ takeBalancedContent open close rest

-- | Process step for balanced content
processBalancedStep :: String -> String -> Int -> String -> String
                    -> (Int, String, String)
processBalancedStep open close n acc str
    | open `isPrefixOf` str =
        (n+1, acc ++ take (length open) str, drop (length open) str)
    | close `isPrefixOf` str =
        if n == 1
        then (0, acc, "")
        else (n-1, acc ++ take (length close) str, drop (length close) str)
    | null str = (n, acc, "")
    | otherwise =
        (n, acc ++ [head str], tail str)

-- | Take balanced content between tags
takeBalancedContent :: String -> String -> String -> String
takeBalancedContent open close = go 1 ""
  where
    go 0 acc _ = acc
    go _ acc [] = acc
    go n acc str =
        let (n', acc', str') = processBalancedStep open close n acc str
        in go n' acc' str'

-- | Extract content between tags without Maybe
extractTagContent' :: String -> String -> String -> String
extractTagContent' open close str = 
    case dropToTag open str of
        "" -> ""
        rest -> takeToTag close rest

-- | Create attribute pattern
createAttrPattern :: String -> String
createAttrPattern attr = attr ++ "=\""

-- | Extract attribute from tag
extractAttribute :: String -> String -> Maybe String
extractAttribute attr str =
    let attrPattern = createAttrPattern attr
        parts = dropToTag attrPattern str
    in if null parts
       then Nothing
       else Just $ takeToChar '"' parts

-- | Extract attribute without Maybe
extractAttribute' :: String -> String -> Maybe String
extractAttribute' attr str =
    let attrPattern = createAttrPattern attr
        parts = dropToTag attrPattern str
    in if null parts
       then Nothing
       else Just $ takeToChar '"' parts

-- | Drop content until the specified tag
dropToTag :: String -> String -> String
dropToTag _ [] = []
dropToTag tag str@(x:xs)
    | tag `isPrefixOf` str = drop (length tag) str
    | otherwise = dropToTag tag xs

-- | Process start of drop to end tag
processStartDropToEnd :: String -> String -> String
processStartDropToEnd tag str =
    let start = dropToTag tag str
    in if null start then [] else drop (length tag) start

-- | Drop content until after the end tag
dropToEndTag :: String -> String -> String
dropToEndTag tag = processStartDropToEnd tag

-- | Drop until specific tag is found
dropUntilTag :: String -> String -> String
dropUntilTag _ [] = []
dropUntilTag tag str@(x:xs)
    | tag `isPrefixOf` str = str
    | otherwise = dropUntilTag tag xs

-- | Take content until the specified tag
takeToTag :: String -> String -> String
takeToTag _ [] = []
takeToTag tag str@(x:xs)
    | tag `isPrefixOf` str = []
    | otherwise = x : takeToTag tag xs

-- | Take content until the specified char
takeToChar :: Char -> String -> String
takeToChar _ [] = []
takeToChar c (x:xs)
    | x == c = []
    | otherwise = x : takeToChar c xs

-- | Drop content until the specified char
dropToChar :: Char -> String -> String
dropToChar _ [] = []
dropToChar c str@(x:xs)
    | x == c = str
    | otherwise = dropToChar c xs

-- | Format document components
formatDocumentComponents :: String -> String -> String -> String
formatDocumentComponents header content suffix =
    concat [header, "\n", content, "\n", suffix]

-- | Create document open tag
createDocOpenTag :: String
createDocOpenTag = "<document>"

-- | Create document close tag
createDocCloseTag :: String
createDocCloseTag = "</document>"

-- | Print document as XML
printXML :: Document -> String
printXML doc =
    let header = createDocOpenTag
        content = printXMLHeader (documentHeader doc)
        body = printXMLBody (documentContent doc)
        suffix = createDocCloseTag
    in formatDocumentComponents header content (body ++ suffix)

-- | Format author information
formatAuthor :: Maybe String -> String
formatAuthor = maybe "" formatAuthorTag
  where
    formatAuthorTag a = "    <author>" ++ escapeXML a ++ "</author>\n"

-- | Format date information
formatDate :: Maybe String -> String
formatDate = maybe "" formatDateTag
  where
    formatDateTag d = "    <date>" ++ escapeXML d ++ "</date>\n"

-- | Format header title tag
formatHeaderTitle :: String -> String
formatHeaderTitle title = 
    "  <header title=\"" ++ escapeXML title ++ "\">\n"

-- | Format header close tag
formatHeaderClose :: String
formatHeaderClose = "  </header>"

-- | Print header as XML
printXMLHeader :: Header -> String
printXMLHeader header = concat
    [ formatHeaderTitle (headerTitle header)
    , formatAuthor (headerAuthor header)
    , formatDate (headerDate header)
    , formatHeaderClose
    ]

-- | Format body opening tag
formatBodyOpenTag :: String
formatBodyOpenTag = "  <body>\n"

-- | Format body closing tag
formatBodyCloseTag :: String
formatBodyCloseTag = "  </body>"

-- | Format body opening and closing tags
formatBodyTags :: String -> String
formatBodyTags content = 
    concat [formatBodyOpenTag, content, formatBodyCloseTag]

-- | Print body as XML
printXMLBody :: [Content] -> String
printXMLBody content = 
    formatBodyTags (concatMap (printXMLContent 2) content)

-- | Create indentation
createIndent :: Int -> String
createIndent indent = replicate (indent * 2) ' '

-- | Format text content
formatTextContent :: Int -> String -> String
formatTextContent indent text = 
    createIndent indent ++ escapeXML text

-- | Format tag start
formatTagStart :: Int -> String -> String
formatTagStart indent tagName =
    createIndent indent ++ "<" ++ tagName ++ ">"

-- | Format tag end
formatTagEnd :: String -> String
formatTagEnd tagName = "</" ++ tagName ++ ">\n"

-- | Format bold content
formatBoldContent :: Int -> Content -> String
formatBoldContent indent content = concat
    [ formatTagStart indent "bold"
    , printXMLInlineContent content
    , formatTagEnd "bold"
    ]

-- | Format italic content
formatItalicContent :: Int -> Content -> String
formatItalicContent indent content = concat
    [ formatTagStart indent "italic"
    , printXMLInlineContent content
    , formatTagEnd "italic"
    ]

-- | Format code content
formatCodeContent :: Int -> Content -> String
formatCodeContent indent content = concat
    [ formatTagStart indent "code"
    , printXMLInlineContent content
    , formatTagEnd "code"
    ]

-- | Format link attribute
formatLinkAttr :: String -> String
formatLinkAttr url = " url=\"" ++ escapeXML url ++ "\">"

-- | Create link prefix
createLinkPrefix :: Int -> String -> String
createLinkPrefix indent url =
    createIndent indent ++ "<link" ++ formatLinkAttr url

-- | Format link content
formatLinkContent :: Int -> String -> [Content] -> String
formatLinkContent indent url content = 
    let prefix = createLinkPrefix indent url
        contentText = concatMap printXMLInlineContent content
        suffix = formatTagEnd "link"
    in concat [prefix, contentText, suffix]

-- | Format image attribute
formatImageAttr :: String -> String
formatImageAttr url = " url=\"" ++ escapeXML url ++ "\">"

-- | Create image prefix
createImagePrefix :: Int -> String -> String
createImagePrefix indent url =
    createIndent indent ++ "<image" ++ formatImageAttr url

-- | Format image content
formatImageContent :: Int -> String -> [Content] -> String
formatImageContent indent url alt = 
    let prefix = createImagePrefix indent url
        altText = concatMap printXMLInlineContent alt
        suffix = formatTagEnd "image"
    in concat [prefix, altText, suffix]

-- | Format paragraph content
formatParagraphContent :: Int -> [Content] -> String
formatParagraphContent indent content = concat
    [ formatTagStart indent "paragraph"
    , concatMap printXMLInlineContent content
    , formatTagEnd "paragraph"
    ]

-- | Format section attribute
formatSectionAttr :: String -> String
formatSectionAttr title = " title=\"" ++ escapeXML title ++ "\">\n"

-- | Create section prefix
createSectionPrefix :: Int -> String -> String
createSectionPrefix indent title =
    createIndent indent ++ "<section" ++ formatSectionAttr title

-- | Format section inner content
formatSectionInner :: Int -> [Content] -> String
formatSectionInner indent content =
    concatMap (printXMLContent (indent + 1)) content

-- | Format section suffix
formatSectionSuffix :: Int -> String
formatSectionSuffix indent =
    createIndent indent ++ formatTagEnd "section"

-- | Format section content
formatSectionContent :: Int -> String -> [Content] -> String
formatSectionContent indent title content =
    let prefix = createSectionPrefix indent title
        body = formatSectionInner indent content
        suffix = formatSectionSuffix indent
    in concat [prefix, body, suffix]

-- | Format code block opening
formatCodeBlockOpen :: Int -> String
formatCodeBlockOpen indent = 
    formatTagStart indent "codeblock" ++ "\n"

-- | Format code block content
formatCodeBlockContent :: Int -> String -> String
formatCodeBlockContent indent code = concat
    [ formatCodeBlockOpen indent
    , createIndent (indent + 1) ++ escapeXML code ++ "\n"
    , createIndent indent ++ formatTagEnd "codeblock"
    ]

-- | Format list opening
formatListOpen :: Int -> String
formatListOpen indent = 
    formatTagStart indent "list" ++ "\n"

-- | Format list items
formatListItems :: Int -> [[Content]] -> String
formatListItems indent items =
    concatMap (printXMLListItem (indent + 1)) items

-- | Format list closing
formatListClose :: Int -> String
formatListClose indent =
    createIndent indent ++ formatTagEnd "list"

-- | Format list content
formatListContent :: Int -> [[Content]] -> String
formatListContent indent items = concat
    [ formatListOpen indent
    , formatListItems indent items
    , formatListClose indent
    ]

-- | Determine content output format
determineContentOutput :: Int -> Content -> String
determineContentOutput indent (Text text) = 
    formatTextContent indent text
determineContentOutput indent (Bold content) = 
    formatBoldContent indent content
determineContentOutput indent (Italic content) = 
    formatItalicContent indent content
determineContentOutput indent (Code content) = 
    formatCodeContent indent content
determineContentOutput indent (Link url content) = 
    formatLinkContent indent url content
determineContentOutput indent (Image url alt) = 
    formatImageContent indent url alt
determineContentOutput indent (Paragraph content) = 
    formatParagraphContent indent content
determineContentOutput indent (Section title content) = 
    formatSectionContent indent title content
determineContentOutput indent (CodeBlock code) = 
    formatCodeBlockContent indent code
determineContentOutput indent (List items) = 
    formatListContent indent items

-- | Print content as XML with indentation
printXMLContent :: Int -> Content -> String
printXMLContent indent content = determineContentOutput indent content

-- | Print list item as XML
printXMLListItem :: Int -> [Content] -> String
printXMLListItem indent content = 
    formatParagraphContent indent content

-- | Format bold inline content
formatInlineBold :: Content -> String
formatInlineBold content = 
    "<bold>" ++ printXMLInlineContent content ++ "</bold>"

-- | Format italic inline content
formatInlineItalic :: Content -> String
formatInlineItalic content = 
    "<italic>" ++ printXMLInlineContent content ++ "</italic>"

-- | Format code inline content
formatInlineCode :: Content -> String
formatInlineCode content = 
    "<code>" ++ printXMLInlineContent content ++ "</code>"

-- | Determine inline content format
determineInlineFormat :: Content -> String
determineInlineFormat (Text text) = escapeXML text
determineInlineFormat (Bold content) = formatInlineBold content
determineInlineFormat (Italic content) = formatInlineItalic content
determineInlineFormat (Code content) = formatInlineCode content
determineInlineFormat _ = "" -- Other content types should not appear inline

-- | Print inline content as XML
printXMLInlineContent :: Content -> String
printXMLInlineContent content = determineInlineFormat content

-- | Escape XML special characters
escapeXML :: String -> String
escapeXML = concatMap escapeChar
  where
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '&' = "&amp;"
    escapeChar '"' = "&quot;"
    escapeChar '\'' = "&apos;"
    escapeChar c   = [c]