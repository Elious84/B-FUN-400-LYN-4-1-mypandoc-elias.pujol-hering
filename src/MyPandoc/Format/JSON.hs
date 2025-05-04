{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- JSON
-}

module MyPandoc.Format.JSON where

import MyPandoc.Document.Types
import MyPandoc.Parser.Types
import MyPandoc.Parser.Core
import Control.Applicative (Alternative(..))
import Data.Maybe (catMaybes, fromMaybe)
import Data.List (intercalate)
import qualified Data.Char as Char

parseJSON :: Parser Document
parseJSON = Parser $ \input -> 
    case parseJSONDocument input of
        Just doc -> Just (doc, "")
        Nothing  -> Nothing

parseJSONDocument :: String -> Maybe Document
parseJSONDocument input =
    let trimmed = dropWhile Char.isSpace input
    in if null trimmed || head trimmed /= '{'
       then Nothing
       else parseJSONObject trimmed

parseJSONObject :: String -> Maybe Document
parseJSONObject input = 
    let content = takeInsideBraces input
        fields = splitFields content
        headerField = findField "header" fields
        bodyField = findField "body" fields
    in do
        header <- parseHeader headerField
        body <- parseBody bodyField
        return $ Document header body

parseHeader :: Maybe String -> Maybe Header
parseHeader Nothing = Just $ Header "" Nothing Nothing
parseHeader (Just content) = 
    let headerContent = takeInsideBraces content
        fields = splitFields headerContent
        title = findField "title" fields
        author = findField "author" fields
        date = findField "date" fields
    in Just $ Header 
        (fromMaybe "" $ extractString =<< title)
        (extractString =<< author)
        (extractString =<< date)

parseBody :: Maybe String -> Maybe [Content]
parseBody Nothing = Just []
parseBody (Just content) = 
    let bodyContent = takeInsideArray content
    in Just $ parseBodyContent bodyContent

-- FIXED: Improved body content parsing to handle nested structures
parseBodyContent :: String -> [Content]
parseBodyContent content =
    let elements = splitArrayElements content
    in map parseContent elements

-- FIXED: Improved content parsing for nested structures
parseContent :: String -> Content
parseContent content =
    let trimmed = dropWhile Char.isSpace content
    in case trimmed of
        '[':_ -> parseParagraphContent trimmed
        '{':_ -> parseObjectContent trimmed
        '"':_ -> Text (extractStringLiteral trimmed)
        _ -> Text trimmed

-- FIXED: New function to parse paragraph content
parseParagraphContent :: String -> Content
parseParagraphContent content =
    let elements = splitArrayElements (takeInsideArray content)
    in Paragraph (map parseContent elements)

-- FIXED: Improved object content parsing
parseObjectContent :: String -> Content
parseObjectContent content =
    let objectContent = takeInsideBraces content
        fields = splitFields objectContent
        typeField = extractTypeField fields
    in handleContentByType typeField fields

extractTypeField :: [(String, String)] -> Maybe String
extractTypeField [] = Nothing
extractTypeField fields = 
    if null (fst (head fields))
    then Nothing
    else Just (fst (head fields))

-- FIXED: Improved content type handling
handleContentByType :: Maybe String -> [(String, String)] -> Content
handleContentByType (Just "bold") fields = parseBoldObject fields
handleContentByType (Just "italic") fields = parseItalicObject fields
handleContentByType (Just "code") fields = parseCodeObject fields
handleContentByType (Just "link") fields = parseLinkObject fields
handleContentByType (Just "image") fields = parseImageObject fields
handleContentByType (Just "section") fields = parseSectionObject fields
handleContentByType (Just "codeblock") fields = parseCodeblockObject fields
handleContentByType (Just "list") fields = parseListObject fields
handleContentByType (Just typeName) fields = 
    Text (fromMaybe "" $ lookup typeName fields)
handleContentByType Nothing _ = Text ""

parseBoldObject :: [(String, String)] -> Content
parseBoldObject fields = case lookup "bold" fields of
    Just boldContent -> Bold (parseContent boldContent)
    Nothing -> Text ""

parseItalicObject :: [(String, String)] -> Content
parseItalicObject fields = case lookup "italic" fields of
    Just italicContent -> Italic (parseContent italicContent)
    Nothing -> Text ""

parseCodeObject :: [(String, String)] -> Content
parseCodeObject fields = case lookup "code" fields of
    Just codeContent -> Code (parseContent codeContent)
    Nothing -> Text ""

parseLinkObject :: [(String, String)] -> Content
parseLinkObject fields = case findField "link" fields of
    Nothing -> Text ""
    Just content -> parseLinkContent content

parseLinkContent :: String -> Content
parseLinkContent content =
    let linkContent = takeInsideBraces content
        linkFields = splitFields linkContent
        url = fromMaybe "" $ extractString =<< findField "url" linkFields
        contentField = findField "content" linkFields
    in Link url (parseContentItems contentField)

parseImageObject :: [(String, String)] -> Content
parseImageObject fields = case findField "image" fields of
    Nothing -> Text ""
    Just content -> parseImageContent content

parseImageContent :: String -> Content
parseImageContent content =
    let imageContent = takeInsideBraces content
        imageFields = splitFields imageContent
        url = fromMaybe "" $ extractString =<< findField "url" imageFields
        altField = findField "alt" imageFields
    in Image url (parseContentItems altField)

-- FIXED: Improved section parsing to properly handle nested content
parseSectionObject :: [(String, String)] -> Content
parseSectionObject fields = case findField "section" fields of
    Nothing -> Text ""
    Just content -> parseSectionContent content

parseSectionContent :: String -> Content
parseSectionContent content =
    let sectionContent = takeInsideBraces content
        sectionFields = splitFields sectionContent
        title = fromMaybe "" $ extractString
            =<< findField "title" sectionFields
        contentField = findField "content" sectionFields
        innerContent = parseContentItems contentField
    in Section title innerContent

parseCodeblockObject :: [(String, String)] -> Content
parseCodeblockObject fields = case findField "codeblock" fields of
    Nothing -> Text ""
    Just content -> parseCodeblockContent content

indentStr :: Int -> String
indentStr n = replicate (n * 2) ' '

printJSONStructure :: Int -> String -> String -> String
printJSONStructure indent name content =
    let indent1 = indentStr (indent + 1)
    in concat
        [ indentStr indent, "{\n"
        , indent1, "\"", name, "\": {\n"
        , content
        , indent1, "}\n"
        , indentStr indent, "}"
        ]

printJSONPair :: String -> String -> String
printJSONPair name value = 
    "    \"" ++ name ++ "\": " ++ value ++ ",\n"

printJSONArrayField :: String -> Int -> [Content] -> String
printJSONArrayField name indent contents =
    let indent2 = indentStr indent
        indent3 = indentStr (indent + 1)
        contentStrs = map (printJSONContent (indent + 1)) contents
    in concat
        [ indent2, "\"", name, "\": [\n"
        , intercalate ",\n" contentStrs
        , "\n", indent2, "]\n"
        ]

-- FIXED: CodeBlock takes a String, not [Content]
parseCodeblockContent :: String -> Content
parseCodeblockContent content =
    let codeArray = takeInsideArray content
        elements = splitArrayElements codeArray
    in if null elements 
       then CodeBlock ""
       else CodeBlock (extractTextContent (head elements))

extractTextContent :: String -> String
extractTextContent str = 
    case parseContent str of
        Text t -> t
        _      -> ""

parseListObject :: [(String, String)] -> Content
parseListObject fields = case findField "list" fields of
    Nothing -> Text ""
    Just content -> parseListContent content

parseListContent :: String -> Content
parseListContent content =
    let listArray = takeInsideArray content
        elements = splitArrayElements listArray
    in List (map parseListItem elements)

-- FIXED: Improved handling of content items
parseContentItems :: Maybe String -> [Content]
parseContentItems Nothing = []
parseContentItems (Just field) = 
    let array = takeInsideArray field
        elements = splitArrayElements array
    in map parseContent elements

parseListItem :: String -> [Content]
parseListItem content =
    let itemArray = takeInsideArray content
        elements = splitArrayElements itemArray
    in map parseContent elements

takeInsideBraces :: String -> String
takeInsideBraces str =
    let str' = dropWhile (\c -> c /= '{') str
    in if null str'
       then ""
       else takeBalanced '{' '}' (tail str')

takeInsideArray :: String -> String
takeInsideArray str =
    let str' = dropWhile (\c -> c /= '[') str
    in if null str'
       then ""
       else takeBalanced '[' ']' (tail str')

takeBalanced :: Char -> Char -> String -> String
takeBalanced open close = go 0 ""
  where
    go 0 acc [] = acc
    go _ acc [] = acc
    go 0 acc (c:cs) | c == close = acc
    go n acc (c:cs) | c == open  = go (n+1) (acc ++ [c]) cs
    go n acc (c:cs) | c == close = go (n-1) (acc ++ [c]) cs
    go n acc (c:cs) = go n (acc ++ [c]) cs

splitFields :: String -> [(String, String)]
splitFields str = map parseField (splitByComma str)
  where
    parseField s =
        let (name, rest) = break (== ':') s
            value = if null rest then "" else tail rest
        in (extractFieldName name, value)

extractFieldName :: String -> String
extractFieldName s =
    let trimmed = dropWhile Char.isSpace s
    in extractQuotedOrPlain trimmed

extractQuotedOrPlain :: String -> String
extractQuotedOrPlain "" = ""
extractQuotedOrPlain s
    | head s == '"' && last s == '"' = init (tail s)
    | otherwise = s

splitArrayElements :: String -> [String]
splitArrayElements = splitByComma 

splitByComma :: String -> [String]
splitByComma = go 0 0 ""
  where
    go _ _ acc [] = [acc]
    go 0 0 acc (c:cs) | c == ',' = acc : go 0 0 "" cs
    go b a acc (c:cs) | c == '{' = go (b+1) a (acc ++ [c]) cs
    go b a acc (c:cs) | c == '}' = go (b-1) a (acc ++ [c]) cs
    go b a acc (c:cs) | c == '[' = go b (a+1) (acc ++ [c]) cs
    go b a acc (c:cs) | c == ']' = go b (a-1) (acc ++ [c]) cs
    go b a acc (c:cs) = go b a (acc ++ [c]) cs

extractStringLiteral :: String -> String
extractStringLiteral = extractFromTrimmed . dropWhile Char.isSpace

extractFromTrimmed :: String -> String
extractFromTrimmed "" = ""
extractFromTrimmed ('"':rest) = 
    let (str, _) = extractEscapedString rest
    in str
extractFromTrimmed _ = ""

extractEscapedString :: String -> (String, String)
extractEscapedString = go "" False
  where
    go acc _ [] = (acc, "")
    go acc True (c:cs) = go (acc ++ [c]) False cs
    go acc False ('\\':cs) = go acc True cs
    go acc False ('"':cs) = (acc, '"':cs)
    go acc False (c:cs) = go (acc ++ [c]) False cs

extractString :: String -> Maybe String
extractString = extractStringFromTrimmed . dropWhile Char.isSpace

extractStringFromTrimmed :: String -> Maybe String
extractStringFromTrimmed "" = Nothing
extractStringFromTrimmed s
    | head s /= '"' = Nothing
    | otherwise = 
        let (str, rest) = extractEscapedString (tail s)
        in extractEndQuote (str, rest)

extractEndQuote :: (String, String) -> Maybe String
extractEndQuote (str, rest)
    | null rest || head rest /= '"' = Nothing
    | otherwise = Just str

findField :: String -> [(String, String)] -> Maybe String
findField name fields = lookup name fields

-- FIXED: Ensure consistent document structure in JSON output
printJSON :: Document -> String
printJSON doc = concat
    [ "{\n"
    , "  \"header\": ", printJSONHeader (documentHeader doc), ",\n"
    , "  \"body\": ", printJSONBody (documentContent doc), "\n"
    , "}"
    ]

printJSONHeader :: Header -> String
printJSONHeader header = concat
    [ "{\n"
    , "    \"title\": ", printJSONString (headerTitle header)
    , printOptionalField "author" (headerAuthor header)
    , printOptionalField "date" (headerDate header)
    , "\n  }"
    ]

printOptionalField :: String -> Maybe String -> String
printOptionalField _ Nothing = ""
printOptionalField name (Just value) = 
    ",\n    \"" ++ name ++ "\": " ++ printJSONString value

-- FIXED: Ensure consistent structure in JSON body with paragraphs
printJSONBody :: [Content] -> String
printJSONBody content = concat
    [ "[\n"
    , intercalate ",\n"
        (map (printJSONContent 2) (ensureConsistentStructure content))
    , "\n  ]"
    ]

-- FIXED: Helper function to ensure consistent document structure
ensureConsistentStructure :: [Content] -> [Content]
ensureConsistentStructure = map wrapIfNeeded
  where
    wrapIfNeeded (Text t) = Paragraph [Text t]
    wrapIfNeeded (Italic t) = Paragraph [Italic t]
    wrapIfNeeded (Bold t) = Paragraph [Bold t]
    wrapIfNeeded (Code t) = Paragraph [Code t]
    wrapIfNeeded other = other

printJSONContent :: Int -> Content -> String
printJSONContent indent (Text text) =
    replicate (indent * 2) ' ' ++ printJSONString text
printJSONContent indent (Bold content') = 
    printJSONWrapper indent "bold" content'
printJSONContent indent (Italic content') = 
    printJSONWrapper indent "italic" content'
printJSONContent indent (Code content') = 
    printJSONWrapper indent "code" content'
printJSONContent indent (Link url content') = 
    printJSONLink indent url content'
printJSONContent indent (Image url alt) = 
    printJSONImage indent url alt
printJSONContent indent (Paragraph content') = 
    printJSONArray indent content'
printJSONContent indent (Section title content') = 
    printJSONSection indent title content'
printJSONContent indent (CodeBlock code) = 
    printJSONCodeBlock indent code
printJSONContent indent (List items) = 
    printJSONList indent items

printJSONWrapper :: Int -> String -> Content -> String
printJSONWrapper indent name content = concat
    [ replicate (indent * 2) ' ', "{\n"
    , replicate ((indent + 1) * 2) ' ', "\"", name, "\": "
    , printJSONContent (indent + 1) content, "\n"
    , replicate (indent * 2) ' ', "}"
    ]

printJSONLink :: Int -> String -> [Content] -> String
printJSONLink indent url content = printJSONStructure indent "link" $
    printJSONPair "url" (printJSONString url) ++
    printJSONArrayField "content" (indent + 2) content

printJSONImage :: Int -> String -> [Content] -> String
printJSONImage indent url alt = printJSONStructure indent "image" $
    printJSONPair "url" (printJSONString url) ++
    printJSONArrayField "alt" (indent + 2) alt

printJSONArray :: Int -> [Content] -> String
printJSONArray indent content = concat
    [ replicate (indent * 2) ' ', "[\n"
    , intercalate ",\n" (map (printJSONContent (indent + 1)) content)
    , "\n", replicate (indent * 2) ' ', "]"
    ]

printJSONSection :: Int -> String -> [Content] -> String
printJSONSection indent title content = printJSONStructure indent "section" $
    printJSONPair "title" (printJSONString title) ++
    printJSONArrayField "content" (indent + 2) content

-- FIXED: CodeBlock takes a String, not [Content]
printJSONCodeBlock :: Int -> String -> String
printJSONCodeBlock indent code = concat
    [ replicate (indent * 2) ' ', "{\n"
    , replicate ((indent + 1) * 2) ' ', "\"codeblock\": [\n"
    , replicate ((indent + 2) * 2) ' ' ++ printJSONString code ++ "\n"
    , replicate ((indent + 1) * 2) ' ', "]\n"
    , replicate (indent * 2) ' ', "}"
    ]

printJSONList :: Int -> [[Content]] -> String
printJSONList indent items = concat
    [ replicate (indent * 2) ' ', "{\n"
    , replicate ((indent + 1) * 2) ' ', "\"list\": [\n"
    , intercalate ",\n" (map (printJSONListItem (indent + 2)) items)
    , "\n", replicate ((indent + 1) * 2) ' ', "]\n"
    , replicate (indent * 2) ' ', "}"
    ]

printJSONListItem :: Int -> [Content] -> String
printJSONListItem indent content = concat
    [ replicate (indent * 2) ' ', "[\n"
    , intercalate ",\n" (map (printJSONContent (indent + 1)) content)
    , "\n", replicate (indent * 2) ' ', "]"
    ]

printJSONString :: String -> String
printJSONString str = "\"" ++ concatMap escapeJSONChar str ++ "\""

escapeJSONChar :: Char -> String
escapeJSONChar '"'  = "\\\""
escapeJSONChar '\\' = "\\\\"
escapeJSONChar '\n' = "\\n"
escapeJSONChar '\r' = "\\r"
escapeJSONChar '\t' = "\\t"
escapeJSONChar '\b' = "\\b"
escapeJSONChar '\f' = "\\f"
escapeJSONChar c    = [c]