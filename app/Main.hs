module Main where

import Options.Applicative
import System.Exit (exitWith, ExitCode(..))
import System.IO (hPutStrLn, stderr)
import Control.Exception (catch)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import System.FilePath (takeExtension)
import qualified Data.ByteString.Lazy as B

import Options (Options(..), parseOptions)
import Document (Document)
import FormatDetector (detectFormat)
import Parser.XML (parseXML)
import Parser.JSON (parseJSON)
import Parser.Markdown (parseMarkdown)
import Formatter.XML (formatXML)
import Formatter.JSON (formatJSON)
import Formatter.Markdown (formatMarkdown)

main :: IO ()
main = do
  options <- execParser parseOptions
  runWithOptions options

runWithOptions :: Options -> IO ()
runWithOptions Options{..} = do

  unless (outputFormat `elem` ["xml", "json", "markdown"]) $ do
    hPutStrLn stderr $ "Invalid output format: " ++ outputFormat
    exitWith (ExitFailure 84)
  -- Read input file
  fileContent <- B.readFile inputFile `catch` \e -> do
    hPutStrLn stderr $ "Error reading input file: " ++ show (e :: IOError)
    exitWith (ExitFailure 84)
  -- Detect format if not specified
  let detectedFormat = case inputFormat of
        Just format -> format
        Nothing -> detectFormat (takeExtension inputFile) (B.toStrict fileContent)
  -- Parse input based on format
  document <- case detectedFormat of
    "xml" -> parseXML (B.unpack fileContent)
    "json" -> parseJSON (B.unpack fileContent)
    "markdown" -> parseMarkdown (B.unpack fileContent)
    _ -> do
      hPutStrLn stderr $ "Unknown or unsupported input format: " ++ detectedFormat
      exitWith (ExitFailure 84)
  -- Format output
  let formattedOutput = case outputFormat of
        "xml" -> formatXML document
        "json" -> formatJSON document
        "markdown" -> formatMarkdown document
        _ -> error "This should not happen due to validation"
  -- Write output
  case outputFile of
    Just file -> writeFile file formattedOutput
    Nothing -> putStrLn formattedOutput
