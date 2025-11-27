module Input.Keyboard
    ( KeyMapping
    , buildKeyMapping
    ) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Utils.Types

type KeyMapping = Map.Map Key Input

buildKeyMapping :: Set.Set Input -> Map.Map Input Key -> KeyMapping
buildKeyMapping alpha declared =
    let eligibleInputs = Set.filter isMappableInput alpha
        missing = Set.difference eligibleInputs (Map.keysSet declared)
        freeKeys = filter (`notElem` Map.elems declared) availableKeys
        auto = Map.fromList (zip (Set.toList missing) freeKeys)
        reversedDeclared = Map.fromList [(k,v) | (v,k) <- Map.toList declared, isMappableInput v]
    in reversedDeclared `Map.union` Map.fromList [(k,v) | (v,k) <- Map.toList auto]

availableKeys :: [Key]
availableKeys = ['a'..'z'] ++ ['0'..'9']

isMappableInput :: Input -> Bool
isMappableInput (Dir d) = d `elem` [U, D, F, B]
isMappableInput (Btn _) = True
