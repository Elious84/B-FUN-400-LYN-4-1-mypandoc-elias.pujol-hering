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
    let parseOption [] options = return options
        parseOption ("-i":file:rest) options = parseOption rest (options { inputFile = file })
        parseOption ("--input":file:rest) options = parseOption rest (options { inputFile = file })
        parseOption ("-f":format:rest) options = parseOption rest (options { outputFormat = format })
        parseOption ("--format":format:rest) options = parseOption rest (options { outputFormat = format })
        parseOption ("-o":file:rest) options = parseOption rest (options { outputFile = Just file })
        parseOption ("--output":file:rest) options = parseOption rest (options { outputFile = Just file })
        parseOption ("-e":format:rest) options = parseOption rest (options { inputFormat = Just format })
        parseOption ("--extension":format:rest) options = parseOption rest (options { inputFormat = Just format })
        parseOption ("-h":_) _ = showHelp >> exitWith ExitSuccess
        parseOption ("--help":_) _ = showHelp >> exitWith ExitSuccess
        parseOption (unknown:_) _ = do
            hPutStrLn stderr $ "Unknown option: " ++ unknown
            showHelp
            exitWith (ExitFailure 84)
    
    options <- parseOption args (Options "" "" Nothing Nothing)
    
    -- Validate required options
    when (null (inputFile options)) $ do
        hPutStrLn stderr "Missing required option: --input/-i"
        showHelp
        exitWith (ExitFailure 84)
    
    when (null (outputFormat options)) $ do
        hPutStrLn stderr "Missing required option: --format/-f"
        showHelp
        exitWith (ExitFailure 84)
    
    return options

-- Display help message
showHelp :: IO ()
showHelp = do
    putStrLn "mypandoc - a simple document converter"
    putStrLn "Usage: mypandoc [OPTIONS]"
    putStrLn ""
    putStrLn "Options:"
    putStrLn "  -i, --input INFILE       Path to input file"
    putStrLn "  -f, --format FORMAT      Output format (xml, json, markdown)"
    putStrLn "  -o, --output OUTFILE     Path to output file (optional)"
    putStrLn "  -e, --extension FORMAT   Input format (xml, json, markdown) (optional)"
    putStrLn "  -h, --help               Show this help message"

-- Detect file format from extension without filepath dependency
detectFileExtension :: String -> String
detectFileExtension filename =
    case reverse (takeWhileExt (reverse filename)) of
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