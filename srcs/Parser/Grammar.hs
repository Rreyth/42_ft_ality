module Parser.Grammar (parseGrammarFile) where

import Utils.Types
import Data.Char (isSpace)
import Data.List (isPrefixOf, nub, findIndex, tails)
import qualified Data.Map as Map
import qualified Data.Set as Set

type RawRule = ([String], MoveName)

parseGrammarFile :: FilePath -> IO Grammar
parseGrammarFile path = do
    content <- readFile path
    let ls = lines content
        (kmLines, ruleLines) = extractSections ls
        keymap = parseKeymap kmLines
        rawRules = map parseRuleLine (filter isRule ruleLines)
        rules = map (uncurry parseEventRule) rawRules
        alpha = Set.fromList $ nub [ i | Rule evts _ <- rules, i <- extractInputs evts ]
    return Grammar { rules = rules, alphabet = alpha, keymap = keymap }

-- Sections

extractSections :: [String] -> ([String], [String])
extractSections ls =
    let km = takeBetween "[keymap]" "[/keymap]" ls
        rs = takeWhile (/= "[/grammar]") $ dropWhile (not . isRule) ls
    in (km, rs)

takeBetween :: String -> String -> [String] -> [String]
takeBetween start end xs =
    let afterStart = dropWhile (not . (== start)) xs
    in case afterStart of
        (_:rest) -> takeWhile (/= end) rest
        _ -> []

-- Keymap parsing

parseKeymap :: [String] -> Map.Map Input Key
parseKeymap = Map.fromList . map parseKeymapLine . filter valid
    where
        valid l = not (null l) && '=' `elem` l
        parseKeymapLine l =
            let (k,v) = break (== '=') l
            in (parseInput (trim k), head (trim (drop 1 v)))

-- Rule parsing

isRule :: String -> Bool
isRule l =
    case splitOnArrow l of
        Just (lhs, rhs) ->
            not (null (words lhs)) && not (null (trim rhs))
        Nothing -> False

splitOnArrow :: String -> Maybe (String, String)
splitOnArrow s =
    let (lhs, rest) = breakSubstring "->" s
    in if "->" `isPrefixOf` rest
        then Just (lhs, drop 2 rest)
        else Nothing

breakSubstring :: String -> String -> (String, String)
breakSubstring pat str =
    case findIndex (isPrefixOf pat) (tails str) of
        Just idx -> splitAt idx str
        Nothing  -> (str, "")

parseRuleLine :: String -> RawRule
parseRuleLine l =
    case splitOnArrow l of
        Just (lhs, rhs) ->
            let tokens = map trim (split ',' (trim lhs))
                name = trim rhs
            in (tokens, name)
        Nothing -> error $ "Invalid rule line: " ++ l

parseEventRule :: [String] -> MoveName -> Rule
parseEventRule tokens name =
    let evts = map parseEvent tokens
    in Rule evts name

-- Event / Input parsing

parseEvent :: String -> Event
parseEvent s
    | "[Hold " `isPrefixOf` s = Hold (parseInput (init (drop 6 s)))
    | "[" `isPrefixOf` s && '+' `elem` s = Combo (map parseInput (split '+' (stripBrackets s)))
    | "[" `isPrefixOf` s = Press (parseInput (stripBrackets s))
    | otherwise = Press (parseInput s)

parseInput :: String -> Input
parseInput s = case trim s of
    "U"  -> Dir U;  "D"  -> Dir D;  "F"  -> Dir F;  "B"  -> Dir B
    "UF" -> Dir UF; "UB" -> Dir UB; "DF" -> Dir DF; "DB" -> Dir DB
    "FP" -> Btn FP; "FK" -> Btn FK; "BP" -> Btn BP; "BK" -> Btn BK
    "BL" -> Btn BL; "TH" -> Btn TH; "FS" -> Btn FS; "KA" -> Btn KA
    _    -> error ("Unknown input: |" ++ s ++ "|")

extractInputs :: [Event] -> [Input]
extractInputs = concatMap go
    where
        go (Press i) = [i]
        go (Hold i) = [i]
        go (Combo is) = is

-- Utils

stripBrackets :: String -> String
stripBrackets s = init (tail s)

split :: Char -> String -> [String]
split _ "" = []
split c s =
    let (x, rest) = break (== c) s
    in x : case rest of
        [] -> []
        (_:xs) -> split c xs

trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace
