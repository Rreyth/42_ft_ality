module Automaton.Build (buildAutomaton, insertSequence) where

import Automaton.Types
import qualified Data.Map as M

buildAutomaton :: [( [Token], MoveName )] -> Automaton
buildAutomaton rules = foldl insertRule emptyAuto rules
    where
        emptyAuto = Automaton 0 M.empty M.empty
        insertRule auto (token, name) = insertSequence auto token name

insertSequence :: Automaton -> [Token] -> MoveName -> Automaton
insertSequence = undefined  --TODO