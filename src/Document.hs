{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Document
-}

module Document (
  Document(..),
  Header(..),
  Content(..)
) where

data Document = Document
  { docHeader :: Header
  , docBody :: [Content]
  } deriving (Show, Eq)

data Header = Header
  { title :: String
  , author :: Maybe String
  , date :: Maybe String
  } deriving (Show, Eq)

data Content
  = Paragraph String
  | Section (Maybe String) [Content]
  | CodeBlock (Maybe String) String
  | List [Content]
  | Item String
  | Bold String
  | Italic String
  | InlineCode String
  deriving (Show, Eq)