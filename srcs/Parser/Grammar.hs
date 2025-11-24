module Parser.Grammar
  ( Token
  , MoveName
  , Rule(..)
  , Grammar(..)
  , parseGrammarFile
  ) where

import System.IO
import Data.Char (isSpace)
import qualified Data.Set as Set

-- Data structures
type Token = String
type MoveName = String

data Rule = Rule
    { tokens   :: [Token]
    , moveName :: MoveName
    } deriving (Show, Eq)

data Grammar = Grammar
    { rules    :: [Rule]
    , alphabet :: Set.Set Token
    } deriving (Show, Eq)

-- Parsing
parseGrammarFile :: FilePath -> IO Grammar
parseGrammarFile path = do
    handle <- openFile path ReadMode
    rules <- loop handle []
    hClose handle
    let alphabet = extractAlphabet rules
    return (Grammar rules alphabet)

loop :: Handle -> [Rule] -> IO [Rule]
loop h acc = do
    eof <- hIsEOF h
    if eof
        then return (reverse acc)
        else do
            line <- hGetLine h
            case parseLine line of
                Nothing -> loop h acc
                Just rule -> do
                    loop h (rule : acc)

-- Parsing a single line
parseLine :: String -> Maybe Rule
parseLine rawLine =
    let line = trim (stripComment rawLine)
    in if null line
        then Nothing
        else case splitArrow line of
            Just (lhs, rhs) ->
                let toks = extractTokens lhs
                    name = trim rhs
                in if null toks || null name
                    then Nothing
                    else Just (Rule toks name)
            Nothing -> Nothing

-- Token extraction
extractTokens :: String -> [Token]
extractTokens lhs =
    let parts = splitByComma lhs
        cleaned = map trim parts
    in filter (not . null) cleaned

-- Alphabet extraction
extractAlphabet :: [Rule] -> Set.Set Token
extractAlphabet rules =
    Set.fromList (concatMap tokens rules)

-- Utilities
stripComment :: String -> String
stripComment = takeWhile (/= '#')

trim :: String -> String
trim = f . f
    where f = reverse . dropWhile isSpace

splitArrow :: String -> Maybe (String, String)
splitArrow str =
    case breakSubstring "->" str of
        Just (a,b) -> Just (a, drop 2 b)
        Nothing    -> Nothing

splitByComma :: String -> [String]
splitByComma [] = [""]
splitByComma (',':xs) = "" : splitByComma xs
splitByComma (x:xs) =
    let (y:ys) = splitByComma xs
    in (x:y) : ys

-- simple substring search
breakSubstring :: String -> String -> Maybe (String, String)
breakSubstring pat str = go "" str
    where
        go _ [] = Nothing
        go acc s@(x:xs)
            | pat `prefixOf` s = Just (reverse acc, s)
            | otherwise = go (x:acc) xs

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (p:ps) (x:xs) = p == x && prefixOf ps xs
