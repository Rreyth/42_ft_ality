module Automaton.Build
    ( buildAutomaton
    ) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import qualified Utils.Types as T
import Automaton.Types

buildAutomaton :: T.Grammar -> Automaton
buildAutomaton grammar =
    let rs = T.rules grammar
        (trans, finals, nextState) =
            foldl addRule (Map.empty, Map.empty, 1) rs
        alpha = T.alphabet grammar
    in Automaton
        { start       = 0
        , alphabet    = alpha
        , transitions = trans
        , finals      = finals
        }


addRule
    :: (Transition, Map.Map T.State [T.MoveName], T.State)
    -> T.Rule
    -> (Transition, Map.Map T.State [T.MoveName], T.State)
addRule (trans, finals, nextState) (T.Rule evts name) =
    let (trans', nextState', lastState) = insertEvents trans 0 evts nextState
        finals' = Map.insertWith (++) lastState [name] finals
    in (trans', finals', nextState')


insertEvents :: Transition -> T.State -> [T.Event] -> T.State -> (Transition, T.State, T.State)
insertEvents trans current [] nextState = (trans, nextState, current)
insertEvents trans current (e:es) nextState =
    case Map.lookup (current, e) trans of
        Just next ->
            insertEvents trans next es nextState
        Nothing ->
            let newState = nextState
                trans' = Map.insert (current, e) newState trans
            in insertEvents trans' newState es (nextState + 1)