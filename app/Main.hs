{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-elias.pujol-hering
-- File description:
-- Main
-}

module Main (main) where

import qualified MyPandoc.CLI as CLI
import Options.Applicative
import System.Exit (exitWith, ExitCode(..))
import System.IO (hPutStrLn, stderr)
import Control.Exception (catch, IOException)

main :: IO ()
main = parseOptions >>= runSafely

parseOptions :: IO CLI.Options
parseOptions = execParser optionsWithInfo
  where
    optionsWithInfo = info (CLI.optionsParser <**> helper)
        ( fullDesc
        <> progDesc "Convert documents between formats"
        <> header "mypandoc - document conversion tool" )

runSafely :: CLI.Options -> IO ()
runSafely opts = catch (CLI.runWithOptions opts) handleError

handleError :: IOException -> IO ()
handleError e =
    hPutStrLn stderr ("Error: " ++ show e) >>
    exitWith (ExitFailure 84)
