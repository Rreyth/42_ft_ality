module Automaton.Types
    ( Transition
    , Automaton(..)
    ) where

import qualified Data.Map as Map
import qualified Data.Set as Set
import Utils.Types

--        δ     :            Q   ×  Σ   → Q
type Transition = Map.Map (State, Token) State

data Automaton = Automaton
    { start         :: State
    , alphabet      :: Set.Set Token
    , transitions   :: Transition
    , finals        :: Map.Map State [MoveName]
    } deriving (Show)
