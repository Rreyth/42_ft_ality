module Main where

import System.Environment (getArgs)
import Data.Char (toLower)
import System.Exit (exitFailure, exitSuccess)
import Parser.Grammar
import Automaton.Build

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
    grammar <- parseGrammarFile path
    putStrLn "=== Parsed Rules ==="
    mapM_ print (rules grammar)
    putStrLn ""
    putStrLn "=== Alphabet ==="
    mapM_ print (alphabet grammar)
    putStrLn "\n=== Building automaton... ==="
    let automaton = buildAutomaton grammar
    print automaton
    -- TODO
    -- build mapping
    -- run