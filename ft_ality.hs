module Main where

import System.Environment
import Parser.Grammar
import Automaton.Build
import Automaton.Run
import Input.Keyboard
import UI.Console

main :: IO ()
main = do
    args <- getArgs
    case args of
      [grammarPath] -> runProgram grammarPath
      _ -> putStrLn "Usage: ./ft_ality <grammar file>"

runProgram :: FilePath -> IO ()
runProgram path = do
    rules <- parseGrammarFile path
    let automaton = buildAutomaton rules
    putStrLn "Automaton trained!"
    -- TODO
    -- build mapping
    -- enter loop
