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

-- | Parse JSON document using a simplified approach
parseJSON :: Parser Document
parseJSON = Parser $ \input -> 
    case parseJSONDocument input of
        Just doc -> Just (doc, "")  -- Consume all input
        Nothing  -> Nothing

-- | Parse JSON document manually
parseJSONDocument :: String -> Maybe Document
parseJSONDocument input =
    let trimmed = dropWhile Char.isSpace input
    in if null trimmed || head trimmed /= '{'
       then Nothing
       else parseJSONObject trimmed

-- | Parse a JSON object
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

-- | Parse header field
parseHeader :: Maybe String -> Maybe Header
parseHeader Nothing = Just $ Header "" Nothing Nothing  -- Default header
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

-- | Parse body field
parseBody :: Maybe String -> Maybe [Content]
parseBody Nothing = Just []  -- Default empty body
parseBody (Just content) = 
    let bodyContent = takeInsideArray content
    in Just $ parseBodyContent bodyContent

-- | Parse body content
parseBodyContent :: String -> [Content]
parseBodyContent content =
    let elements = splitArrayElements content
    in map parseContent elements

-- | Parse a content element
parseContent :: String -> Content
parseContent content =
    let trimmed = dropWhile Char.isSpace content
    in contentByFirstChar trimmed

-- | Select content type based on first character
contentByFirstChar :: String -> Content
contentByFirstChar "" = Text ""
contentByFirstChar (c:cs) = case c of
    '[' -> parseArrayContent (c:cs)
    '{' -> parseObjectContent (c:cs)
    '"' -> Text (extractStringLiteral (c:cs))
    _   -> Text (c:cs)

-- | Parse an array as content
parseArrayContent :: String -> Content
parseArrayContent content =
    let elements = splitArrayElements (takeInsideArray content)
    in Paragraph (map parseContent elements)

-- | Parse an object as content
parseObjectContent :: String -> Content
parseObjectContent content =
    let objectContent = takeInsideBraces content
        fields = splitFields objectContent
        typeField = extractTypeField fields
    in handleContentByType typeField fields

-- | Extract type field from object fields
extractTypeField :: [(String, String)] -> Maybe String
extractTypeField [] = Nothing
extractTypeField fields = Just (fst (head fields))

-- | Handle content based on its type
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

-- | Parse a bold object
parseBoldObject :: [(String, String)] -> Content
parseBoldObject fields = case lookup "bold" fields of
    Just boldContent -> Bold (parseContent boldContent)
    Nothing -> Text ""

-- | Parse an italic object
parseItalicObject :: [(String, String)] -> Content
parseItalicObject fields = case lookup "italic" fields of
    Just italicContent -> Italic (parseContent italicContent)
    Nothing -> Text ""

-- | Parse a code object
parseCodeObject :: [(String, String)] -> Content
parseCodeObject fields = case lookup "code" fields of
    Just codeContent -> Code (parseContent codeContent)
    Nothing -> Text ""

-- | Parse a link object
parseLinkObject :: [(String, String)] -> Content
parseLinkObject fields = case findField "link" fields of
    Nothing -> Text ""
    Just content -> parseLinkContent content

-- | Parse link content
parseLinkContent :: String -> Content
parseLinkContent content =
    let linkContent = takeInsideBraces content
        linkFields = splitFields linkContent
        url = fromMaybe "" $ extractString =<< findField "url" linkFields
        contentField = findField "content" linkFields
    in Link url (parseContentItems contentField)

-- | Parse image object
parseImageObject :: [(String, String)] -> Content
parseImageObject fields = case findField "image" fields of
    Nothing -> Text ""
    Just content -> parseImageContent content

-- | Parse image content
parseImageContent :: String -> Content
parseImageContent content =
    let imageContent = takeInsideBraces content
        imageFields = splitFields imageContent
        url = fromMaybe "" $ extractString =<< findField "url" imageFields
        altField = findField "alt" imageFields
    in Image url (parseContentItems altField)

-- | Parse section object
parseSectionObject :: [(String, String)] -> Content
parseSectionObject fields = case findField "section" fields of
    Nothing -> Text ""
    Just content -> parseSectionContent content

-- | Parse section content
parseSectionContent :: String -> Content
parseSectionContent content =
    let sectionContent = takeInsideBraces content
        sectionFields = splitFields sectionContent
        title = fromMaybe "" $ extractString
            =<< findField "title" sectionFields
        contentField = findField "content" sectionFields
    in Section title (parseContentItems contentField)

-- | Parse a code block object
parseCodeblockObject :: [(String, String)] -> Content
parseCodeblockObject fields = case findField "codeblock" fields of
    Nothing -> Text ""
    Just content -> parseCodeblockContent content



-- | Helper functions for JSON formatting
indentStr :: Int -> String
indentStr n = replicate (n * 2) ' '

-- | Print a JSON structure with a given name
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

-- | Print a JSON name-value pair
printJSONPair :: String -> String -> String
printJSONPair name value = 
    "    \"" ++ name ++ "\": " ++ value ++ ",\n"

-- | Print a JSON array field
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

-- | Parse code block content
parseCodeblockContent :: String -> Content
parseCodeblockContent content =
    let codeArray = takeInsideArray content
        elements = splitArrayElements codeArray
    in if null elements 
       then CodeBlock ""
       else CodeBlock (extractTextContent (head elements))

-- | Extract text content from content
extractTextContent :: String -> String
extractTextContent str = 
    case parseContent str of
        Text t -> t
        _      -> ""

-- | Parse a list object
parseListObject :: [(String, String)] -> Content
parseListObject fields = case findField "list" fields of
    Nothing -> Text ""
    Just content -> parseListContent content

-- | Parse list content
parseListContent :: String -> Content
parseListContent content =
    let listArray = takeInsideArray content
        elements = splitArrayElements listArray
    in List (map parseListItem elements)

-- | Parse content items from a field
parseContentItems :: Maybe String -> [Content]
parseContentItems Nothing = []
parseContentItems (Just field) = 
    let array = takeInsideArray field
        elements = splitArrayElements array
    in map parseContent elements

-- | Parse a list item
parseListItem :: String -> [Content]
parseListItem content =
    let itemArray = takeInsideArray content
        elements = splitArrayElements itemArray
    in map parseContent elements

-- | Take content inside braces
takeInsideBraces :: String -> String
takeInsideBraces str =
    let str' = dropWhile (\c -> c /= '{') str
    in if null str'
       then ""
       else takeBalanced '{' '}' (tail str')

-- | Take content inside array brackets
takeInsideArray :: String -> String
takeInsideArray str =
    let str' = dropWhile (\c -> c /= '[') str
    in if null str'
       then ""
       else takeBalanced '[' ']' (tail str')

-- | Take balanced content between opening and closing delimiters
takeBalanced :: Char -> Char -> String -> String
takeBalanced open close = go 0 ""
  where
    go 0 acc [] = acc
    go _ acc [] = acc
    go 0 acc (c:cs) | c == close = acc
    go n acc (c:cs) | c == open  = go (n+1) (acc ++ [c]) cs
    go n acc (c:cs) | c == close = go (n-1) (acc ++ [c]) cs
    go n acc (c:cs) = go n (acc ++ [c]) cs

-- | Split fields in a JSON object
splitFields :: String -> [(String, String)]
splitFields str = map parseField (splitByComma str)
  where
    parseField s =
        let (name, rest) = break (== ':') s
            value = if null rest then "" else tail rest
        in (extractFieldName name, value)

-- | Extract field name from a JSON key
extractFieldName :: String -> String
extractFieldName s =
    let trimmed = dropWhile Char.isSpace s
    in extractQuotedOrPlain trimmed

-- | Extract quoted or plain field name
extractQuotedOrPlain :: String -> String
extractQuotedOrPlain "" = ""
extractQuotedOrPlain s
    | head s == '"' && last s == '"' = init (tail s)  -- Remove quotes
    | otherwise = s

-- | Split array elements
splitArrayElements :: String -> [String]
splitArrayElements = splitByComma 

-- | Split a string by comma, respecting nested structures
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

-- | Extract string from a JSON string literal
extractStringLiteral :: String -> String
extractStringLiteral = extractFromTrimmed . dropWhile Char.isSpace

-- | Extract string from trimmed content
extractFromTrimmed :: String -> String
extractFromTrimmed "" = ""
extractFromTrimmed ('"':rest) = 
    let (str, _) = extractEscapedString rest
    in str
extractFromTrimmed _ = ""

-- | Extract a string with escaped quotes
extractEscapedString :: String -> (String, String)
extractEscapedString = go "" False
  where
    go acc _ [] = (acc, "")
    go acc True (c:cs) = go (acc ++ [c]) False cs  -- Escaped character
    go acc False ('\\':cs) = go acc True cs        -- Escape character
    go acc False ('"':cs) = (acc, '"':cs)          -- End of string
    go acc False (c:cs) = go (acc ++ [c]) False cs -- Normal character

-- | Extract string from a field value
extractString :: String -> Maybe String
extractString = extractStringFromTrimmed . dropWhile Char.isSpace

-- | Extract string from trimmed value
extractStringFromTrimmed :: String -> Maybe String
extractStringFromTrimmed "" = Nothing
extractStringFromTrimmed s
    | head s /= '"' = Nothing
    | otherwise = 
        let (str, rest) = extractEscapedString (tail s)
        in extractEndQuote (str, rest)

-- | Extract end quote
extractEndQuote :: (String, String) -> Maybe String
extractEndQuote (str, rest)
    | null rest || head rest /= '"' = Nothing
    | otherwise = Just str

-- | Find a field in a list of fields
findField :: String -> [(String, String)] -> Maybe String
findField name fields = lookup name fields

-- | Print document as JSON
printJSON :: Document -> String
printJSON doc = concat
    [ "{\n"
    , "  \"header\": ", printJSONHeader (documentHeader doc), ",\n"
    , "  \"body\": ", printJSONBody (documentContent doc), "\n"
    , "}"
    ]

-- | Print header as JSON
printJSONHeader :: Header -> String
printJSONHeader header = concat
    [ "{\n"
    , "    \"title\": ", printJSONString (headerTitle header)
    , printOptionalField "author" (headerAuthor header)
    , printOptionalField "date" (headerDate header)
    , "\n  }"
    ]

-- | Print optional field
printOptionalField :: String -> Maybe String -> String
printOptionalField _ Nothing = ""
printOptionalField name (Just value) = 
    ",\n    \"" ++ name ++ "\": " ++ printJSONString value

-- | Print body as JSON
printJSONBody :: [Content] -> String
printJSONBody content = concat
    [ "[\n"
    , intercalate ",\n" (map (printJSONContent 2) content)
    , "\n  ]"
    ]

-- | Print content as JSON with indentation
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

-- | Print JSON wrapper for simple content types
printJSONWrapper :: Int -> String -> Content -> String
printJSONWrapper indent name content = concat
    [ replicate (indent * 2) ' ', "{\n"
    , replicate ((indent + 1) * 2) ' ', "\"", name, "\": "
    , printJSONContent (indent + 1) content, "\n"
    , replicate (indent * 2) ' ', "}"
    ]

-- | Print JSON link
printJSONLink :: Int -> String -> [Content] -> String
printJSONLink indent url content = printJSONStructure indent "link" $
    printJSONPair "url" (printJSONString url) ++
    printJSONArrayField "content" (indent + 2) content

-- | Print JSON image
printJSONImage :: Int -> String -> [Content] -> String
printJSONImage indent url alt = printJSONStructure indent "image" $
    printJSONPair "url" (printJSONString url) ++
    printJSONArrayField "alt" (indent + 2) alt

-- | Print JSON array
printJSONArray :: Int -> [Content] -> String
printJSONArray indent content = concat
    [ replicate (indent * 2) ' ', "[\n"
    , intercalate ",\n" (map (printJSONContent (indent + 1)) content)
    , "\n", replicate (indent * 2) ' ', "]"
    ]

-- | Print JSON section
printJSONSection :: Int -> String -> [Content] -> String
printJSONSection indent title content = printJSONStructure indent "section" $
    printJSONPair "title" (printJSONString title) ++
    printJSONArrayField "content" (indent + 2) content

-- | Print JSON code block
printJSONCodeBlock :: Int -> String -> String
printJSONCodeBlock indent code = concat
    [ replicate (indent * 2) ' ', "{\n"
    , replicate ((indent + 1) * 2) ' ', "\"codeblock\": [\n"
    , replicate ((indent + 2) * 2) ' ', printJSONString code, "\n"
    , replicate ((indent + 1) * 2) ' ', "]\n"
    , replicate (indent * 2) ' ', "}"
    ]

-- | Print JSON list
printJSONList :: Int -> [[Content]] -> String
printJSONList indent items = concat
    [ replicate (indent * 2) ' ', "{\n"
    , replicate ((indent + 1) * 2) ' ', "\"list\": [\n"
    , intercalate ",\n" (map (printJSONListItem (indent + 2)) items)
    , "\n", replicate ((indent + 1) * 2) ' ', "]\n"
    , replicate (indent * 2) ' ', "}"
    ]

-- | Print list item as JSON
printJSONListItem :: Int -> [Content] -> String
printJSONListItem indent content = concat
    [ replicate (indent * 2) ' ', "[\n"
    , intercalate ",\n" (map (printJSONContent (indent + 1)) content)
    , "\n", replicate (indent * 2) ' ', "]"
    ]

-- | Print JSON string (with escaping)
printJSONString :: String -> String
printJSONString str = "\"" ++ concatMap escapeJSONChar str ++ "\""

-- | Escape JSON special characters
escapeJSONChar :: Char -> String
escapeJSONChar '"'  = "\\\""
escapeJSONChar '\\' = "\\\\"
escapeJSONChar '\n' = "\\n"
escapeJSONChar '\r' = "\\r"
escapeJSONChar '\t' = "\\t"
escapeJSONChar '\b' = "\\b"
escapeJSONChar '\f' = "\\f"
escapeJSONChar c    = [c]