module Main where

import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import Data.Char (toLower)
import Control.Exception (try, IOException)
import System.IO (hPutStrLn, stderr)

import Parser.Grammar
import Utils.Types
import Automaton.Build
import Input.Keyboard
import UI.Console (displayMapping)
import UI.Graphical (runSDL)

main :: IO ()
main = do
    args <- getArgs
    let lowered = map (map toLower) args

    case lowered of
        ["-h"]      -> printHelp
        ["--help"]  -> printHelp
        [path]      -> runProgram path
        []          -> cliError "No grammar file provided."
        _           -> cliError "Too many arguments provided."


cliError :: String -> IO ()
cliError msg = do
    hPutStrLn stderr ("Error: " ++ msg)
    putStrLn ""
    printUsage
    exitFailure


printUsage :: IO ()
printUsage =
    putStrLn "Usage: ./ft_ality [-h|--help] <grammar file>"


printHelp :: IO ()
printHelp = do
    printUsage
    putStrLn ""
    putStrLn "Arguments:"
    putStrLn "\tgrammar file\tmove set rules for the automaton."
    putStrLn "Options:"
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
                keyMapping = buildKeyMapping (alphabet grammar) (keymap grammar)

            displayMapping keyMapping
            runSDL automaton keyMapping
