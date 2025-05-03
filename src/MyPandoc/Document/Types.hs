{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Types
-}


module MyPandoc.Document.Types where

-- | Document header with title and optional author and date
data Header = Header
    { headerTitle  :: String        -- ^ Document title (required)
    , headerAuthor :: Maybe String  -- ^ Document author (optional)
    , headerDate   :: Maybe String  -- ^ Document date (optional)
    } deriving (Show, Eq)

-- | Content element for representing document content
data Content
    = Text String                   -- ^ Plain text content
    | Bold Content                  -- ^ Bold formatted content
    | Italic Content                -- ^ Italic formatted content
    | Code Content                  -- ^ Code formatted content
    | Link 
        { linkUrl :: String         -- ^ URL for links
        , linkContent :: [Content]  -- ^ Content displayed for the link
        }
    | Image 
        { imageUrl :: String        -- ^ URL for images
        , imageAlt :: [Content]     -- ^ Alt text for the image
        }
    | Paragraph [Content]           -- ^ Paragraph containing content elements
    | Section 
        { sectionTitle :: String    -- ^ Section title (can be empty)
        , sectionContent :: [Content] -- ^ Content within the section
        }
    | CodeBlock String              -- ^ Block of code
    | List [[Content]]              -- ^ List of content items
    deriving (Show, Eq)

-- | Complete document with header and content
data Document = Document
    { documentHeader :: Header      -- ^ Document header
    , documentContent :: [Content]  -- ^ Document content
    } deriving (Show, Eq)

-- | Create an empty document with just a title
emptyDocument :: String -> Document
emptyDocument title = Document
    { documentHeader = Header
        { headerTitle = title
        , headerAuthor = Nothing
        , headerDate = Nothing
        }
    , documentContent = []
    }

-- | Add content to a document
addContent :: Document -> Content -> Document
addContent doc content = doc
    { documentContent = documentContent doc ++ [content] }

-- | Add text paragraph to a document
addParagraph :: Document -> String -> Document
addParagraph doc text = addContent doc (Paragraph [Text text])

-- | Add a section to a document
addSection :: Document -> String -> [Content] -> Document
addSection doc title content = addContent doc (Section title content)

-- | Set document author
setAuthor :: Document -> String -> Document
setAuthor doc author = doc
    { documentHeader = (documentHeader doc) { headerAuthor = Just author } }

-- | Set document date
setDate :: Document -> String -> Document
setDate doc date = doc
    { documentHeader = (documentHeader doc) { headerDate = Just date } }