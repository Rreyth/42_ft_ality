module Automaton.Types where

import qualified Data.Map as M

type    State = Int
type    Token = String
type    MoveName = String

type Transition = M.Map (State, Token) State

data Automaton = Automaton
    { start         :: State
    , transitions   :: Transition
    , finals        :: M.Map State [MoveName]
    }