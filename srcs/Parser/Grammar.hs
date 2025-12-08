module Parser.Grammar (parseGrammarFile) where

import Utils.Types
import Data.Char (isSpace)
import Data.List (isPrefixOf, nub, findIndex, tails, sort)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Either (partitionEithers)
import System.Exit (exitFailure)
import Control.Monad (when)

type RawRule = ([String], MoveName)

parseGrammarFile :: FilePath -> IO Grammar
parseGrammarFile path = do
    content <- readFile path
    let ls = lines content
        (kmLines, ruleLines) = extractSections ls

        parsedKeymap = map parseKeymapLine (filter validKeymapLine kmLines)
        (keymapErrors, keymapPairs) = partitionEithers parsedKeymap
        keymap = Map.fromList keymapPairs

        rawRules = map parseRuleLine (filter isRule ruleLines)
        parsedRules = map (uncurry parseEventRule) rawRules
        (ruleErrors, rules) = partitionEithers parsedRules

        alpha = Set.fromList $ nub [ i | Rule evts _ <- rules, i <- extractInputs evts ]

    mapM_ (putStrLn . ("[Keymap error] " ++)) keymapErrors
    mapM_ (putStrLn . ("[Rule error] " ++)) ruleErrors

    -- at least one rule required
    when (null rules) $ do
        putStrLn "Error: no valid rule found in grammar file."
        exitFailure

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

validKeymapLine :: String -> Bool
validKeymapLine l = not (null l) && '=' `elem` l

parseKeymapLine :: String -> Either String (Input, Key)
parseKeymapLine l =
    let (k, v) = break (== '=') l
        keyStr = trim (drop 1 v)
    in case parseInput (trim k) of
        Just inp ->
            if not (null keyStr)
                then Right (inp, head keyStr)
                else Left $ "No key assigned for input: " ++ k
        Nothing -> Left $ "Unknown input in keymap: " ++ k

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
        Nothing -> ([], "")

parseEventRule :: [String] -> MoveName -> Either String Rule
parseEventRule tokens name =
    case mapM parseEvent tokens of
        Just evts -> Right $ Rule evts name
        Nothing   -> Left $ "Invalid inputs in rule: " ++ unwords tokens

-- Event / Input parsing

parseEvent :: String -> Maybe Event
parseEvent s
    | "[Hold " `isPrefixOf` s =
        case parseInput (init (drop 6 s)) of
            Just i -> Just (Hold i)
            Nothing -> Nothing
    | "[" `isPrefixOf` s && '+' `elem` s =
        let inputs = mapM parseInput (split '+' (stripBrackets s))
        in Combo . sort <$> inputs
    | "[" `isPrefixOf` s = Press <$> parseInput (stripBrackets s)
    | otherwise = Press <$> parseInput s

parseInput :: String -> Maybe Input
parseInput s = case trim s of
    "U"  -> Just (Dir U);  "D"  -> Just (Dir D);  "F"  -> Just (Dir F);  "B"  -> Just (Dir B)
    "UF" -> Just (Dir UF); "UB" -> Just (Dir UB); "DF" -> Just (Dir DF); "DB" -> Just (Dir DB) -- TODO: REMOVE ?
    "FP" -> Just (Btn FP); "FK" -> Just (Btn FK); "BP" -> Just (Btn BP); "BK" -> Just (Btn BK)
    "BL" -> Just (Btn BL); "TH" -> Just (Btn TH); "FS" -> Just (Btn FS); "KA" -> Just (Btn KA)
    _    -> Nothing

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
