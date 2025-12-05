module Main where

import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import Data.Char (toLower)
import qualified Data.Set as Set
import Control.Exception (try, IOException)
import System.IO (hPutStrLn, stderr)

import Parser.Grammar
import Utils.Types
import Automaton.Build
import Input.Keyboard
import UI.Console (displayMapping, runConsole)
import UI.Graphical (runSDL)

main :: IO ()
main = do
    args <- getArgs
    let loweredArgs = map (map toLower) args
        wantsHelp = any (\a -> a == "-h" || a == "--help") loweredArgs
    if wantsHelp
        then do
            printHelp
        else case args of
            [grammarPath] -> runProgram grammarPath
            _ -> do
                putStrLn "Usage: ./ft_ality [-h|--help] <grammar file>"
                exitFailure

printHelp :: IO ()
printHelp = do
    putStrLn "Usage:"
    putStrLn "  ./ft_ality [-h|--help] <grammar file>"
    putStrLn ""
    putStrLn "positional arguments:"
    putStrLn "\tgrammar file\tmove set rules for the automaton."
    putStrLn "optional arguments:"
    putStrLn "\t-h, --help\tshow this help message and exit."
    exitSuccess

runProgram :: FilePath -> IO ()
runProgram path = do
    result <- try (parseGrammarFile path) :: IO (Either IOException Grammar)

    case result of
        Left _ -> do
            hPutStrLn stderr $ "Error: could not read grammar file \"" ++ path ++ "\""
            exitFailure

        Right grammar -> do
            let automaton = buildAutomaton grammar
            let keyMapping = buildKeyMapping (alphabet grammar) (keymap grammar)
            displayMapping keyMapping
            runSDL automaton keyMapping
