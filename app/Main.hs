{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Main
-}
module Main (main) where

import System.Exit (exitWith, ExitCode(..))
import System.IO (hPutStrLn, stderr)
import System.Environment (getArgs)
import Control.Monad (unless, when)
import Data.Maybe (fromMaybe)
import Control.Exception (catch, IOException)
import qualified Parser as MyParser
import Formatter (formatXML, formatJSON, formatMarkdown)

data Options = Options
  { inputFile :: String
  , outputFormat :: String
  , outputFile :: Maybe String
  , inputFormat :: Maybe String
  } deriving (Show)

parseArgs :: [String] -> IO Options
parseArgs args = do
    options <- parseCommandLineOptions args (Options "" "" Nothing Nothing)
    checkRequiredOptions options
    return options

parseCommandLineOptions :: [String] -> Options -> IO Options
parseCommandLineOptions [] options = return options
parseCommandLineOptions ("-i":file:rest) options = 
    parseCommandLineOptions rest (options { inputFile = file })
parseCommandLineOptions ("--input":file:rest) options = 
    parseCommandLineOptions rest (options { inputFile = file })
parseCommandLineOptions ("-f":format:rest) options = 
    parseCommandLineOptions rest (options { outputFormat = format })
parseCommandLineOptions ("--format":format:rest) options = 
    parseCommandLineOptions rest (options { outputFormat = format })
parseCommandLineOptions ("-o":file:rest) options = 
    parseCommandLineOptions rest (options { outputFile = Just file })
parseCommandLineOptions ("--output":file:rest) options = 
    parseCommandLineOptions rest (options { outputFile = Just file })
parseCommandLineOptions ("-e":format:rest) options = 
    parseCommandLineOptions rest (options { inputFormat = Just format })
parseCommandLineOptions ("--extension":format:rest) options = 
    parseCommandLineOptions rest (options { inputFormat = Just format })
parseCommandLineOptions ("-h":_) _ = showHelp >> exitWith ExitSuccess
parseCommandLineOptions ("--help":_) _ = showHelp >> exitWith ExitSuccess
parseCommandLineOptions (unknown:_) _ = handleUnknownOption unknown

handleUnknownOption :: String -> IO Options
handleUnknownOption unknown =
    hPutStrLn stderr ("Unknown option: " ++ unknown) >>
    showHelp >>
    exitWith (ExitFailure 84)

checkRequiredOptions :: Options -> IO ()
checkRequiredOptions options = 
    checkInputFile options >> 
    checkOutputFormat options

checkInputFile :: Options -> IO ()
checkInputFile options =
    when (null (inputFile options)) $
        hPutStrLn stderr "Missing required option: --input/-i" >>
        showHelp >>
        exitWith (ExitFailure 84)

checkOutputFormat :: Options -> IO ()
checkOutputFormat options =
    when (null (outputFormat options)) $
        hPutStrLn stderr "Missing required option: --format/-f" >>
        showHelp >>
        exitWith (ExitFailure 84)

-- Display help message
showHelp :: IO ()
showHelp = putStrLn "mypandoc - a simple document converter" >>
    putStrLn "Usage: mypandoc [OPTIONS]" >>
    putStrLn "" >> putStrLn "Options:" >>
    putStrLn "\t-i, --input INFILE\t\tPath to input file" >>
    putStrLn "\t-f, --format FORMAT\t\tOutput format (xml, json, markdown)" >>
    putStrLn "\t-o, --output OUTFILE\t\tPath to output file (optional)" >>
    putStrLn ("\t-e, --extension FORMAT\t\tInput format (xml, json, " ++
        "markdown) (optional)") >>
    putStrLn "\t-h, --help\t\t\tShow this help message"

-- Detect file format from extension without filepath dependency
detectFileExtension :: String -> String
detectFileExtension filename = case reverse (takeWhileExt (reverse filename)) of
        "xml" -> "xml"
        "json" -> "json"
        "md" -> "markdown"
        "markdown" -> "markdown"
        _ -> ""
    where
        takeWhileExt [] = []
        takeWhileExt ('.':_) = []
        takeWhileExt (c:cs) = c : takeWhileExt cs

main :: IO ()
main = do
    args <- getArgs
    options <- parseArgs args
    
    let inputFile' = inputFile options
        outputFormat' = outputFormat options
        outputFile' = outputFile options
        inputFormat' = inputFormat options
    
    unless (outputFormat' `elem` ["xml", "json", "markdown"]) $ do
        hPutStrLn stderr $ "Invalid output format: " ++ outputFormat'
        exitWith (ExitFailure 84)
    
    fileContent <- readFile inputFile' `catch` \e -> do
        hPutStrLn stderr $ "Error reading input file: " ++ show (e :: IOException)
        exitWith (ExitFailure 84)
    
    let detectedFormat = case inputFormat' of
            Just format -> format
            Nothing -> fromMaybe "" (detectFormat' (detectFileExtension inputFile') fileContent)
    
    document <- case detectedFormat of
        "xml" -> MyParser.parseXML fileContent
        "json" -> MyParser.parseJSON fileContent
        "markdown" -> MyParser.parseMarkdown fileContent
        _ -> do
            hPutStrLn stderr $ "Unknown or unsupported input format: " ++ detectedFormat
            exitWith (ExitFailure 84)
    
    let formattedOutput = case outputFormat' of
            "xml" -> formatXML document
            "json" -> formatJSON document
            "markdown" -> formatMarkdown document
            _ -> error "This should not happen due to validation"
    
    case outputFile' of
        Just file -> writeFile file formattedOutput
        Nothing -> putStrLn formattedOutput

-- Replaces detectFormat from FormatDetector
-- Takes extension and content and returns format
detectFormat' :: String -> String -> Maybe String
detectFormat' ext content
    | ext /= "" = Just ext
    | otherwise = detectFromContent content
    where
        detectFromContent c
            | xmlFormat c = Just "xml"
            | jsonFormat c = Just "json"
            | markdownFormat c = Just "markdown"
            | otherwise = Nothing
        -- Simple heuristics to detect format from content
        xmlFormat c = take 5 (dropWhile (`elem` " \t\n\r") c) == "<?xml" || take 1 (dropWhile (`elem` " \t\n\r") c) == "<"
        jsonFormat c = take 1 (dropWhile (`elem` " \t\n\r") c) == "{" || take 1 (dropWhile (`elem` " \t\n\r") c) == "["
        markdownFormat c = any (\p -> take (length p) c == p) ["#", "- ", "* ", "1. "]