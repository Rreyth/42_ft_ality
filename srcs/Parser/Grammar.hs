module Parser.Grammar (parseGrammarFile) where

import System.IO

parseGrammarFile :: FilePath -> IO [([String], String)]
parseGrammarFile path = do
    contents <- readFile path
    return (map parseLine (lines contents))

parseLine :: String -> ([String], String)
parseLine = undefined -- TODO