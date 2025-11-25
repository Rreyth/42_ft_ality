module Automaton.Build
    ( buildAutomaton
    ) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Utils.Types
import qualified Parser.Grammar as G
import Automaton.Types

buildAutomaton :: G.Grammar -> Automaton
buildAutomaton grammar =
    let rs = G.rules grammar
        (trans, finals, nextState) =
            foldl addRule (Map.empty, Map.empty, 1) rs
        alpha = G.alphabet grammar
    in Automaton
        { start       = 0
        , alphabet    = alpha
        , transitions = trans
        , finals      = finals
        }


addRule
    :: (Transition, Map.Map State [MoveName], State)
    -> G.Rule
    -> (Transition, Map.Map State [MoveName], State)
addRule (trans, finals, nextState) (G.Rule toks name) =
    let (trans', nextState', lastState) = insertTokens trans 0 toks nextState
        finals' = Map.insertWith (++) lastState [name] finals
    in (trans', finals', nextState')


insertTokens :: Transition -> State -> [Token] -> State -> (Transition, State, State)
insertTokens trans current [] nextState = (trans, nextState, current)
insertTokens trans current (t:ts) nextState =
    case Map.lookup (current, t) trans of
        Just next ->
            insertTokens trans next ts nextState
        Nothing ->
            let newState = nextState
                trans' = Map.insert (current, t) newState trans
            in insertTokens trans' newState ts (nextState + 1)