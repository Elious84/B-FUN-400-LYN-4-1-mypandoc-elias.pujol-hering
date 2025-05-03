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

parseXML :: Parser Document
parseXML = Parser $ \input -> 
    case parseXMLDocumentStructured input of
        Just doc -> Just (doc, "")
        Nothing  -> Nothing

extractDocumentContent :: String -> Maybe String
extractDocumentContent input =
    extractTagContent "<document>" "</document>" input

extractHeaderContent :: String -> Maybe String
extractHeaderContent docContent =
    extractTagContent "<header" "</header>" docContent

extractBodyContent :: String -> Maybe String
extractBodyContent docContent =
    extractTagContent "<body>" "</body>" docContent

createHeader :: String -> Maybe String -> Maybe String -> Header
createHeader title authorContent dateContent =
    Header title authorContent dateContent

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

extractTitleAttr :: String -> String
extractTitleAttr headerContent =
    let titleAttr = extractAttribute "title" headerContent
    in fromMaybe "Untitled Document" titleAttr

extractAuthorContent :: String -> Maybe String
extractAuthorContent headerContent =
    extractTagContent "<author>" "</author>" headerContent

extractDateContent :: String -> Maybe String
extractDateContent headerContent =
    extractTagContent "<date>" "</date>" headerContent

extractHeaderInfo :: String -> (String, Maybe String, Maybe String)
extractHeaderInfo headerContent = 
    let title = extractTitleAttr headerContent
        authorContent = extractAuthorContent headerContent
        dateContent = extractDateContent headerContent
    in (title, authorContent, dateContent)

extractDocumentParts :: String -> Maybe (String, String, String)
extractDocumentParts input = do
    documentContent <- extractDocumentContent input
    headerContent <- extractHeaderContent documentContent
    bodyContent <- extractBodyContent documentContent
    return (headerContent, bodyContent, documentContent)

processHeaderContent :: String -> (String, Maybe String, Maybe String)
processHeaderContent headerContent =
    extractHeaderInfo headerContent

processBodyContent :: String -> Maybe [Content]
processBodyContent bodyContent =
    parseXMLBodyContent bodyContent

processBody :: String -> Maybe [Content]
processBody = processBodyContent

getTitle :: (String, Maybe String, Maybe String) -> String
getTitle (title, _, _) = title

getAuthorContent :: (String, Maybe String, Maybe String) -> Maybe String
getAuthorContent (_, author, _) = author

getDateContent :: (String, Maybe String, Maybe String) -> Maybe String
getDateContent (_, _, date) = date

getBodyContent :: (String, String, String) -> String
getBodyContent (_, bodyContent, _) = bodyContent

getFirstComponent :: (String, Maybe String, Maybe String) -> String
getFirstComponent (title, _, _) = title

getSecondComponent :: (String, Maybe String, Maybe String) -> Maybe String
getSecondComponent (_, author, _) = author

getThirdComponent :: (String, Maybe String, Maybe String) -> Maybe String
getThirdComponent (_, _, date) = date

parseHeaderAndExtract :: String -> (String, Maybe String, Maybe String)
parseHeaderAndExtract headerContent =
    processHeaderContent headerContent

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

getDocComponents :: (String, Maybe String, Maybe String) -> 
                   (String, Maybe String, Maybe String)
getDocComponents headerData = 
    ( getTitleFromData headerData
    , getAuthorFromData headerData
    , getDateFromData headerData
    )

getTitleFromData :: (String, Maybe String, Maybe String) -> String
getTitleFromData headerData = getTitle headerData

getAuthorFromData :: (String, Maybe String, Maybe String) -> Maybe String
getAuthorFromData headerData = getAuthorContent headerData

getDateFromData :: (String, Maybe String, Maybe String) -> Maybe String
getDateFromData headerData = getDateContent headerData

createDocFromData :: (String, Maybe String, Maybe String, String) -> Maybe Document
createDocFromData (title, authorContent, dateContent, bodyContent) =
    processBodyAndCreateDoc bodyContent title authorContent dateContent

processBodyAndCreateDoc :: String -> String -> Maybe String -> Maybe String -> 
                          Maybe Document
processBodyAndCreateDoc bodyContent title authorContent dateContent =
    let parsedBody = processBody bodyContent
    in case parsedBody of
        Just content -> createFinalDocument
            title authorContent dateContent content
        Nothing -> Nothing

createFinalDocument :: String -> Maybe String -> Maybe String -> [Content] -> 
                      Maybe Document
createFinalDocument title authorContent dateContent parsedBody =
    Just $ Document 
        (createHeader title authorContent dateContent) 
        parsedBody

extractHeaderData :: (String, String, String) -> (String, Maybe String, Maybe String)
extractHeaderData docParts =
    let parts = getProcessableParts docParts
        headerContent = getHeaderFromParts parts
    in parseHeaderAndExtract headerContent

getProcessableParts :: (String, String, String) -> (String, String)
getProcessableParts (headerContent, bodyContent, _) = 
    (headerContent, bodyContent)

getHeaderFromParts :: (String, String) -> String
getHeaderFromParts (headerContent, _) = headerContent

getBodyFromParts :: (String, String) -> String
getBodyFromParts (_, bodyContent) = bodyContent

parseXMLDocumentStructured :: String -> Maybe Document
parseXMLDocumentStructured input = do
    docParts <- extractDocumentParts input
    
    let documentData = extractDocumentData docParts
    createDocFromData documentData

parseXMLBodyContent :: String -> Maybe [Content]
parseXMLBodyContent content = Just $ parseXMLElements content

extractParagraphContent :: String -> String
extractParagraphContent content =
    extractTagContent' "<paragraph>" "</paragraph>" content

getRemainingAfterParagraph :: String -> String
getRemainingAfterParagraph content =
    dropToEndTag "</paragraph>" content

parseParagraphElement :: String -> (Content, String)
parseParagraphElement content =
    let paraContent = extractParagraphContent content
        remaining = getRemainingAfterParagraph content
    in (Paragraph [parseXMLParagraphContent paraContent], remaining)

extractSectionAttrs :: String -> String
extractSectionAttrs content = 
    let (sectionAttrs, _) = span (/= '>') (drop 8 content)
    in sectionAttrs

extractSectionTitle :: String -> String
extractSectionTitle sectionAttrs =
    let titleAttr = extractAttribute' "title" sectionAttrs
    in fromMaybe "" titleAttr

extractSectionContent :: String -> String
extractSectionContent content =
    extractTagContent' "<section" "</section>" content

getRemainingAfterSection :: String -> String
getRemainingAfterSection content =
    dropToEndTag "</section>" content

processSectionContent :: String -> String -> [Content]
processSectionContent sectionContent title =
    parseXMLElements (dropToTag ">" sectionContent)

parseSectionElement :: String -> (Content, String)
parseSectionElement content =
    let sectionAttrs = extractSectionAttrs content
        title = extractSectionTitle sectionAttrs
        sectionContent = extractSectionContent content
        innerContent = processSectionContent sectionContent title
        remaining = getRemainingAfterSection content
    in (Section title innerContent, remaining)

extractCodeBlockContent :: String -> String
extractCodeBlockContent content =
    extractTagContent' "<codeblock>" "</codeblock>" content

getRemainingAfterCodeBlock :: String -> String
getRemainingAfterCodeBlock content =
    dropToEndTag "</codeblock>" content

parseCodeBlockElement :: String -> (Content, String)
parseCodeBlockElement content =
    let codeContent = extractCodeBlockContent content
        remaining = getRemainingAfterCodeBlock content
    in (CodeBlock codeContent, remaining)

extractListContent :: String -> String
extractListContent content =
    extractTagContent' "<list>" "</list>" content

getRemainingAfterList :: String -> String
getRemainingAfterList content =
    dropToEndTag "</list>" content

parseListElement :: String -> (Content, String)
parseListElement content =
    let listContent = extractListContent content
        remaining = getRemainingAfterList content
        listItems = parseXMLListItems listContent
    in (List listItems, remaining)

processTextContent :: String -> Maybe Content
processTextContent textContent =
    if all isSpace textContent
    then Nothing
    else Just (Text textContent)

getNextTagEnd :: String -> String
getNextTagEnd content =
    dropToChar '>' content

processUnknownTag :: String -> (Maybe Content, String)
processUnknownTag content =
    let nextTagEnd = getNextTagEnd content
        remaining = drop 1 nextTagEnd
    in (Nothing, remaining)

processEndOfBody :: String -> (Maybe Content, String)
processEndOfBody _ = (Nothing, [])

findTextUntilNextTag :: String -> String
findTextUntilNextTag content =
    let nextTagStart = dropToChar '<' content
    in take (length content - length nextTagStart) content

processTextNode :: String -> (Maybe Content, String)
processTextNode content =
    let nextTagStart = dropToChar '<' content
        textContent = findTextUntilNextTag content
        maybeContent = processTextContent textContent
    in (maybeContent, nextTagStart)

parseUnknownOrText :: String -> (Maybe Content, String)
parseUnknownOrText content
    | isPrefixOf "<" content && not (isPrefixOf "</body>" content) =
        processUnknownTag content
    | isPrefixOf "</body>" content = 
        processEndOfBody content
    | otherwise =
        processTextNode content

processParagraphElement :: String -> [Content] -> [Content]
processParagraphElement content _ =
    let (element, remaining) = parseParagraphElement content
    in element : parseXMLElements remaining

processSectionElement :: String -> [Content] -> [Content]
processSectionElement content _ =
    let (element, remaining) = parseSectionElement content
    in element : parseXMLElements remaining

processCodeBlockElement :: String -> [Content] -> [Content]
processCodeBlockElement content _ =
    let (element, remaining) = parseCodeBlockElement content
    in element : parseXMLElements remaining

processListElement :: String -> [Content] -> [Content]
processListElement content _ =
    let (element, remaining) = parseListElement content
    in element : parseXMLElements remaining

processOtherElements :: String -> [Content] -> [Content]
processOtherElements content _ =
    let (maybeElement, remaining) = parseUnknownOrText content
    in case maybeElement of
        Just element -> element : parseXMLElements remaining
        Nothing -> parseXMLElements remaining

data ElementType = ParagraphType | SectionType 
                 | CodeBlockType | ListType | OtherType

determineElementType :: String -> ElementType
determineElementType content
    | isPrefixOf "<paragraph>" content = ParagraphType
    | isPrefixOf "<section" content = SectionType
    | isPrefixOf "<codeblock>" content = CodeBlockType
    | isPrefixOf "<list>" content = ListType
    | otherwise = OtherType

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

parseXMLElements :: String -> [Content]
parseXMLElements "" = []
parseXMLElements content =
    let elementType = determineElementType content
    in processElementByType elementType content []

extractListItemContent :: String -> String
extractListItemContent content =
    extractTagContent' "<paragraph>" "</paragraph>" content

getRemainingAfterListItem :: String -> String
getRemainingAfterListItem content =
    dropToEndTag "</paragraph>" content

createParsedContent :: String -> [[Content]]
createParsedContent paraContent =
    [[parseXMLParagraphContent paraContent]]

processParagraphItem :: String -> [[Content]]
processParagraphItem content =
    let paraContent = extractListItemContent content
        remaining = getRemainingAfterListItem content
        parsedContent = createParsedContent paraContent
    in head parsedContent : parseXMLListItems remaining

findNextParagraph :: String -> String
findNextParagraph content =
    dropUntilTag "<paragraph>" content

skipToNextParagraph :: String -> [[Content]]
skipToNextParagraph content =
    let nextPara = findNextParagraph content
    in if null nextPara then [] else parseXMLListItems nextPara

parseXMLListItems :: String -> [[Content]]
parseXMLListItems "" = []
parseXMLListItems content
    | isPrefixOf "<paragraph>" content =
        processParagraphItem content
    | otherwise =
        skipToNextParagraph content

extractBoldContent :: String -> String
extractBoldContent content =
    extractTagContent' "<bold>" "</bold>" content

parseBoldContent :: String -> Content
parseBoldContent content =
    let boldContent = extractBoldContent content
    in Bold (parseXMLParagraphContent boldContent)

extractItalicContent :: String -> String
extractItalicContent content =
    extractTagContent' "<italic>" "</italic>" content

parseItalicContent :: String -> Content
parseItalicContent content =
    let italicContent = extractItalicContent content
    in Italic (parseXMLParagraphContent italicContent)

extractCodeContent :: String -> String
extractCodeContent content =
    extractTagContent' "<code>" "</code>" content

parseCodeContent :: String -> Content
parseCodeContent content =
    let codeContent = extractCodeContent content
    in Code (parseXMLParagraphContent codeContent)

extractLinkAttrs :: String -> String
extractLinkAttrs content =
    let (linkAttrs, _) = span (/= '>') (drop 5 content)
    in linkAttrs

getLinkUrl :: String -> String
getLinkUrl linkAttrs =
    let urlAttr = extractAttribute' "url" linkAttrs
    in fromMaybe "" urlAttr

extractLinkText :: String -> String
extractLinkText content =
    let linkText = extractTagContent' "<link" "</link>" content
    in dropToTag ">" linkText

parseLinkContent :: String -> Content
parseLinkContent content =
    let linkAttrs = extractLinkAttrs content
        url = getLinkUrl linkAttrs
        linkContent = extractLinkText content
    in Link url [Text linkContent]

extractImageAttrs :: String -> String
extractImageAttrs content =
    let (imageAttrs, _) = span (/= '>') (drop 6 content)
    in imageAttrs

getImageUrl :: String -> String
getImageUrl imageAttrs =
    let urlAttr = extractAttribute' "url" imageAttrs
    in fromMaybe "" urlAttr

extractImageAlt :: String -> String
extractImageAlt content =
    let imageAlt = extractTagContent' "<image" "</image>" content
    in dropToTag ">" imageAlt

parseImageContent :: String -> Content
parseImageContent content =
    let imageAttrs = extractImageAttrs content
        url = getImageUrl imageAttrs
        altContent = extractImageAlt content
    in Image url [Text altContent]

createTextNode :: String -> Content
createTextNode textContent = Text textContent

createParagraphWithText :: String -> Content -> Content
createParagraphWithText textContent remainingContent =
    Paragraph [Text textContent, remainingContent]

processRemainingText :: String -> String -> Content
processRemainingText textContent remaining =
    if null remaining
    then createTextNode textContent
    else createParagraphWithText textContent 
         (parseXMLParagraphContent remaining)

prepareTextContent :: String -> (String, String)
prepareTextContent content =
    let nextTagIndex = findNextTag content
    in if nextTagIndex == -1
       then (content, "")
       else (take nextTagIndex content, drop nextTagIndex content)

parseTextContent :: String -> Content
parseTextContent content =
    let (textContent, remaining) = prepareTextContent content
    in processRemainingText textContent remaining

handleUnknownInlineTag :: String -> Content
handleUnknownInlineTag _ = Text ""

data ContentType = BoldType | ItalicType | CodeType 
                 | LinkType | ImageType 
                 | UnknownTagType | TextType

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

processContentByType :: ContentType -> String -> Content
processContentByType BoldType content = parseBoldContent content
processContentByType ItalicType content = parseItalicContent content
processContentByType CodeType content = parseCodeContent content
processContentByType LinkType content = parseLinkContent content
processContentByType ImageType content = parseImageContent content
processContentByType UnknownTagType _ = handleUnknownInlineTag ""
processContentByType TextType content = parseTextContent content

parseXMLParagraphContent :: String -> Content
parseXMLParagraphContent content =
    let contentType = determineContentType content
    in processContentByType contentType content

findNextTag :: String -> Int
findNextTag = go 0
  where
    go idx [] = -1
    go idx (c:cs)
        | c == '<' = idx
        | otherwise = go (idx + 1) cs

handleFirstStep :: String -> String -> Maybe String
handleFirstStep open str =
    case dropToTag open str of
        "" -> Nothing
        rest -> Just rest

extractTagContent :: String -> String -> String -> Maybe String
extractTagContent open close str = 
    case handleFirstStep open str of
        Nothing -> Nothing
        Just rest -> Just $ takeBalancedContent open close rest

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

takeBalancedContent :: String -> String -> String -> String
takeBalancedContent open close = go 1 ""
  where
    go 0 acc _ = acc
    go _ acc [] = acc
    go n acc str =
        let (n', acc', str') = processBalancedStep open close n acc str
        in go n' acc' str'

extractTagContent' :: String -> String -> String -> String
extractTagContent' open close str = 
    case dropToTag open str of
        "" -> ""
        rest -> takeToTag close rest

createAttrPattern :: String -> String
createAttrPattern attr = attr ++ "=\""

extractAttribute :: String -> String -> Maybe String
extractAttribute attr str =
    let attrPattern = createAttrPattern attr
        parts = dropToTag attrPattern str
    in if null parts
       then Nothing
       else Just $ takeToChar '"' parts

extractAttribute' :: String -> String -> Maybe String
extractAttribute' attr str =
    let attrPattern = createAttrPattern attr
        parts = dropToTag attrPattern str
    in if null parts
       then Nothing
       else Just $ takeToChar '"' parts

dropToTag :: String -> String -> String
dropToTag _ [] = []
dropToTag tag str@(x:xs)
    | tag `isPrefixOf` str = drop (length tag) str
    | otherwise = dropToTag tag xs

processStartDropToEnd :: String -> String -> String
processStartDropToEnd tag str =
    let start = dropToTag tag str
    in if null start then [] else drop (length tag) start

dropToEndTag :: String -> String -> String
dropToEndTag tag = processStartDropToEnd tag

dropUntilTag :: String -> String -> String
dropUntilTag _ [] = []
dropUntilTag tag str@(x:xs)
    | tag `isPrefixOf` str = str
    | otherwise = dropUntilTag tag xs

takeToTag :: String -> String -> String
takeToTag _ [] = []
takeToTag tag str@(x:xs)
    | tag `isPrefixOf` str = []
    | otherwise = x : takeToTag tag xs

takeToChar :: Char -> String -> String
takeToChar _ [] = []
takeToChar c (x:xs)
    | x == c = []
    | otherwise = x : takeToChar c xs

dropToChar :: Char -> String -> String
dropToChar _ [] = []
dropToChar c str@(x:xs)
    | x == c = str
    | otherwise = dropToChar c xs

formatDocumentComponents :: String -> String -> String -> String
formatDocumentComponents header content suffix =
    concat [header, "\n", content, "\n", suffix]

createDocOpenTag :: String
createDocOpenTag = "<document>"

createDocCloseTag :: String
createDocCloseTag = "</document>"

printXML :: Document -> String
printXML doc =
    let header = createDocOpenTag
        content = printXMLHeader (documentHeader doc)
        body = printXMLBody (documentContent doc)
        suffix = createDocCloseTag
    in formatDocumentComponents header content (body ++ suffix)

formatAuthor :: Maybe String -> String
formatAuthor = maybe "" formatAuthorTag
  where
    formatAuthorTag a = "    <author>" ++ escapeXML a ++ "</author>\n"

formatDate :: Maybe String -> String
formatDate = maybe "" formatDateTag
  where
    formatDateTag d = "    <date>" ++ escapeXML d ++ "</date>\n"

formatHeaderTitle :: String -> String
formatHeaderTitle title = 
    "  <header title=\"" ++ escapeXML title ++ "\">\n"

formatHeaderClose :: String
formatHeaderClose = "  </header>"

printXMLHeader :: Header -> String
printXMLHeader header = concat
    [ formatHeaderTitle (headerTitle header)
    , formatAuthor (headerAuthor header)
    , formatDate (headerDate header)
    , formatHeaderClose
    ]

formatBodyOpenTag :: String
formatBodyOpenTag = "  <body>\n"

formatBodyCloseTag :: String
formatBodyCloseTag = "  </body>"

formatBodyTags :: String -> String
formatBodyTags content = 
    concat [formatBodyOpenTag, content, formatBodyCloseTag]

printXMLBody :: [Content] -> String
printXMLBody content = 
    formatBodyTags (concatMap (printXMLContent 2) content)

createIndent :: Int -> String
createIndent indent = replicate (indent * 2) ' '

formatTextContent :: Int -> String -> String
formatTextContent indent text = 
    createIndent indent ++ escapeXML text

formatTagStart :: Int -> String -> String
formatTagStart indent tagName =
    createIndent indent ++ "<" ++ tagName ++ ">"

formatTagEnd :: String -> String
formatTagEnd tagName = "</" ++ tagName ++ ">\n"

formatBoldContent :: Int -> Content -> String
formatBoldContent indent content = concat
    [ formatTagStart indent "bold"
    , printXMLInlineContent content
    , formatTagEnd "bold"
    ]

formatItalicContent :: Int -> Content -> String
formatItalicContent indent content = concat
    [ formatTagStart indent "italic"
    , printXMLInlineContent content
    , formatTagEnd "italic"
    ]

formatCodeContent :: Int -> Content -> String
formatCodeContent indent content = concat
    [ formatTagStart indent "code"
    , printXMLInlineContent content
    , formatTagEnd "code"
    ]

formatLinkAttr :: String -> String
formatLinkAttr url = " url=\"" ++ escapeXML url ++ "\">"

createLinkPrefix :: Int -> String -> String
createLinkPrefix indent url =
    createIndent indent ++ "<link" ++ formatLinkAttr url

formatLinkContent :: Int -> String -> [Content] -> String
formatLinkContent indent url content = 
    let prefix = createLinkPrefix indent url
        contentText = concatMap printXMLInlineContent content
        suffix = formatTagEnd "link"
    in concat [prefix, contentText, suffix]

formatImageAttr :: String -> String
formatImageAttr url = " url=\"" ++ escapeXML url ++ "\">"

createImagePrefix :: Int -> String -> String
createImagePrefix indent url =
    createIndent indent ++ "<image" ++ formatImageAttr url

formatImageContent :: Int -> String -> [Content] -> String
formatImageContent indent url alt = 
    let prefix = createImagePrefix indent url
        altText = concatMap printXMLInlineContent alt
        suffix = formatTagEnd "image"
    in concat [prefix, altText, suffix]

formatParagraphContent :: Int -> [Content] -> String
formatParagraphContent indent content = concat
    [ formatTagStart indent "paragraph"
    , concatMap printXMLInlineContent content
    , formatTagEnd "paragraph"
    ]

formatSectionAttr :: String -> String
formatSectionAttr title = " title=\"" ++ escapeXML title ++ "\">\n"

createSectionPrefix :: Int -> String -> String
createSectionPrefix indent title =
    createIndent indent ++ "<section" ++ formatSectionAttr title

formatSectionInner :: Int -> [Content] -> String
formatSectionInner indent content =
    concatMap (printXMLContent (indent + 1)) content

formatSectionSuffix :: Int -> String
formatSectionSuffix indent =
    createIndent indent ++ formatTagEnd "section"

formatSectionContent :: Int -> String -> [Content] -> String
formatSectionContent indent title content =
    let prefix = createSectionPrefix indent title
        body = formatSectionInner indent content
        suffix = formatSectionSuffix indent
    in concat [prefix, body, suffix]

formatCodeBlockOpen :: Int -> String
formatCodeBlockOpen indent = 
    formatTagStart indent "codeblock" ++ "\n"

formatCodeBlockContent :: Int -> String -> String
formatCodeBlockContent indent code = concat
    [ formatCodeBlockOpen indent
    , createIndent (indent + 1) ++ escapeXML code ++ "\n"
    , createIndent indent ++ formatTagEnd "codeblock"
    ]

formatListOpen :: Int -> String
formatListOpen indent = 
    formatTagStart indent "list" ++ "\n"

formatListItems :: Int -> [[Content]] -> String
formatListItems indent items =
    concatMap (printXMLListItem (indent + 1)) items

formatListClose :: Int -> String
formatListClose indent =
    createIndent indent ++ formatTagEnd "list"

formatListContent :: Int -> [[Content]] -> String
formatListContent indent items = concat
    [ formatListOpen indent
    , formatListItems indent items
    , formatListClose indent
    ]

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

printXMLContent :: Int -> Content -> String
printXMLContent indent content = determineContentOutput indent content

printXMLListItem :: Int -> [Content] -> String
printXMLListItem indent content = 
    formatParagraphContent indent content

formatInlineBold :: Content -> String
formatInlineBold content = 
    "<bold>" ++ printXMLInlineContent content ++ "</bold>"

formatInlineItalic :: Content -> String
formatInlineItalic content = 
    "<italic>" ++ printXMLInlineContent content ++ "</italic>"

formatInlineCode :: Content -> String
formatInlineCode content = 
    "<code>" ++ printXMLInlineContent content ++ "</code>"

determineInlineFormat :: Content -> String
determineInlineFormat (Text text) = escapeXML text
determineInlineFormat (Bold content) = formatInlineBold content
determineInlineFormat (Italic content) = formatInlineItalic content
determineInlineFormat (Code content) = formatInlineCode content
determineInlineFormat _ = ""

printXMLInlineContent :: Content -> String
printXMLInlineContent content = determineInlineFormat content

escapeXML :: String -> String
escapeXML = concatMap escapeChar
  where
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '&' = "&amp;"
    escapeChar '"' = "&quot;"
    escapeChar '\'' = "&apos;"
    escapeChar c   = [c]