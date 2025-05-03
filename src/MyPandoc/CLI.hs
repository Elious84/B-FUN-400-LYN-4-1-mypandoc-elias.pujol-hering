{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- CLI
-}


module MyPandoc.CLI where

import Options.Applicative
import Data.Semigroup ((<>))
import Control.Monad (when)
import System.IO (stderr, hPutStrLn, stdout)
import System.Exit (exitWith, ExitCode(..))
import qualified MyPandoc.Format.XML as XML
import qualified MyPandoc.Format.JSON as JSON
import qualified MyPandoc.Format.Markdown as Markdown
import qualified MyPandoc.Document.Types as Doc
import MyPandoc.Parser.Types (runParser)
import System.IO (readFile, writeFile)
import Data.Char (toLower, isSpace)
import Data.List (isPrefixOf, isSuffixOf)
import MyPandoc.Parser.Core (detectFormat)

-- | Command line options
data Options = Options
    { inputFile    :: FilePath       -- ^ Input file path
    , outputFormat :: String         -- ^ Output format (xml, json, markdown)
    , outputFile   :: Maybe FilePath -- ^ Output file path (optional)
    , inputFormat  :: Maybe String   -- ^ Input format (optional)
    } deriving (Show)

-- | Parser for input options
inputFileOption :: Parser FilePath
inputFileOption = strOption
    ( long "input"
    <> short 'i'
    <> metavar "FILE"
    <> help "Path to input file" )

-- | Parser for output format options
outputFormatOption :: Parser String
outputFormatOption = strOption
    ( long "format"
    <> short 'f'
    <> metavar "FORMAT"
    <> help "Output format (xml, json, markdown)" )

-- | Parser for output file options
outputFileOption :: Parser (Maybe FilePath)
outputFileOption = optional (strOption
    ( long "output"
    <> short 'o'
    <> metavar "FILE"
    <> help "Path to output file" ))

-- | Parser for input format options
inputFormatOption :: Parser (Maybe String)
inputFormatOption = optional (strOption
    ( long "iformat"
    <> short 'e'
    <> metavar "FORMAT"
    <> help "Input format (xml, json, markdown)" ))

-- | Parser for command line options
optionsParser :: Parser Options
optionsParser = Options
    <$> inputFileOption
    <*> outputFormatOption
    <*> outputFileOption
    <*> inputFormatOption

-- | Process document based on formats
processDocument :: Doc.Document -> String -> String
processDocument doc outFmt = case outFmt of
    "xml"      -> XML.printXML doc
    "json"     -> JSON.printJSON doc
    "markdown" -> Markdown.printMarkdown doc
    _          -> errorUnsupportedOutputFormat outFmt

-- | Handle input/output file operations
handleFiles :: Options -> Doc.Document -> String -> IO ()
handleFiles opts doc outFmt = 
    let output = processDocument doc outFmt
    in case outputFile opts of
        Just file -> writeFile file output
        Nothing   -> putStr output

-- | Read input file content
readInputContent :: FilePath -> IO String
readInputContent = readFile

-- | Determine input format
determineInputFormat :: Options -> String -> IO String
determineInputFormat opts content = case inputFormat opts of
    Just f  -> return $ normalizeFormat f
    Nothing -> detectInputFormat (inputFile opts) content

-- | Run with parsed options
runWithOptions :: Options -> IO ()
runWithOptions opts = do
    content <- readInputContent (inputFile opts)
    fmt <- determineInputFormat opts content
    doc <- parseDocument fmt content
    let outFmt = normalizeFormat (outputFormat opts)
    handleFiles opts doc outFmt

-- | Report unsupported input format error
reportUnsupportedInputFormat :: String -> IO Doc.Document
reportUnsupportedInputFormat fmt = 
    hPutStrLn stderr ("Error: Unsupported input format: " ++ fmt) >>
    exitWith (ExitFailure 84)

-- | Parse document based on format
parseDocument :: String -> String -> IO Doc.Document
parseDocument fmt content = case fmt of
    "xml"      -> parseXML content
    "json"     -> parseJSON content
    "markdown" -> parseMarkdown content
    _          -> reportUnsupportedInputFormat fmt

-- | Handle unsupported output format
errorUnsupportedOutputFormat :: String -> a
errorUnsupportedOutputFormat outFmt = error $
    "Error: Unsupported output format: " ++ outFmt

-- | Parse XML content
parseXML :: String -> IO Doc.Document
parseXML content = case runParser XML.parseXML content of
    Just (doc, _) -> return doc
    Nothing      -> failWithParseError "XML"

-- | Parse JSON content
parseJSON :: String -> IO Doc.Document
parseJSON content = case runParser JSON.parseJSON content of
    Just (doc, _) -> return doc
    Nothing      -> failWithParseError "JSON"

-- | Parse Markdown content
parseMarkdown :: String -> IO Doc.Document
parseMarkdown content = case runParser Markdown.parseMarkdown content of
    Just (doc, _) -> return doc
    Nothing      -> failWithParseError "Markdown"

-- | Common function for handling parse failures
failWithParseError :: String -> IO a
failWithParseError format = 
    hPutStrLn stderr ("Error: Failed to parse " ++ format) >>
    exitWith (ExitFailure 84)

-- | Normalize format string (lowercase and trim)
normalizeFormat :: String -> String
normalizeFormat format = 
    case map toLower (trim format) of
        "md" -> "markdown"  -- Add this line to recognize "md" as "markdown"
        other -> other
  where
    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | Get format from file extension
formatFromExtension :: String -> Maybe String
formatFromExtension ext = case map toLower ext of
    "md"       -> Just "markdown"
    "markdown" -> Just "markdown"
    "xml"      -> Just "xml"
    "json"     -> Just "json"
    _          -> Nothing

-- | Detect input format from content and file extension
detectInputFormat :: FilePath -> String -> IO String
detectInputFormat filePath content = 
    case detectFormat content of
        Just format -> return format
        Nothing     -> 
            -- Fallback to file extension if detection fails
            let ext = getFileExtension filePath
            in case formatFromExtension ext of
                Just format -> return format
                Nothing     -> reportUndetectableFormat

-- | Report undetectable format error
reportUndetectableFormat :: IO String
reportUndetectableFormat = 
    hPutStrLn stderr "Error: Could not detect input format" >>
    exitWith (ExitFailure 84)

-- | Get file extension from path (improved)
getFileExtension :: FilePath -> String
getFileExtension path =
    case span (/= '.') (reverse path) of
        (ext, rest) | null rest || null ext -> ""  -- No extension
                    | otherwise             -> reverse ext

-- | Usage description text
usageText :: [String]
usageText = 
    [ "USAGE: ./mypandoc -i ifile -f oformat [-o ofile] [-e iformat]"
    , "       ifile      path to the file to convert"
    , "       oformat    output format (xml, json, markdown, md)"
    , "       ofile      path to the output file"
    , "       iformat    input format (xml, json, markdown, md)"
    ]

-- | Display usage information
displayUsage :: IO ()
displayUsage = 
    mapM_ putStrLn usageText >>
    exitWith (ExitFailure 84)