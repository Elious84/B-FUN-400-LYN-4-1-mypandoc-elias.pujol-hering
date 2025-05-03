{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Types
-}

module MyPandoc.Document.Types where

data Header = Header
    { headerTitle  :: String
    , headerAuthor :: Maybe String
    , headerDate   :: Maybe String
    } deriving (Show, Eq)

data Content
    = Text String
    | Bold Content
    | Italic Content
    | Code Content
    | Link
        { linkUrl :: String
        , linkContent :: [Content]
        }
    | Image
        { imageUrl :: String
        , imageAlt :: [Content]
        }
    | Paragraph [Content]
    | Section
        { sectionTitle :: String
        , sectionContent :: [Content]
        }
    | CodeBlock String
    | List [[Content]]
    deriving (Show, Eq)

data Document = Document
    { documentHeader :: Header
    , documentContent :: [Content]
    } deriving (Show, Eq)

emptyDocument :: String -> Document
emptyDocument title = Document
    { documentHeader = Header
        { headerTitle = title
        , headerAuthor = Nothing
        , headerDate = Nothing
        }
    , documentContent = []
    }

addContent :: Document -> Content -> Document
addContent doc content = doc
    { documentContent = documentContent doc ++ [content] }

addParagraph :: Document -> String -> Document
addParagraph doc text = addContent doc (Paragraph [Text text])

addSection :: Document -> String -> [Content] -> Document
addSection doc title content = addContent doc (Section title content)

setAuthor :: Document -> String -> Document
setAuthor doc author = doc
    { documentHeader = (documentHeader doc) { headerAuthor = Just author } }

setDate :: Document -> String -> Document
setDate doc date = doc
    { documentHeader = (documentHeader doc) { headerDate = Just date } }