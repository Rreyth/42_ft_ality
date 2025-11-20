module Automaton.Run (runToken, isFinal) where

import Automaton.Types
import qualified Data.Map as M

runToken :: Automaton -> State -> Token -> State
runToken auto st tok =
    M.findWithDefault 0 (st, tok) (transitions auto)

isFinal :: Automaton -> State -> [MoveName]
isFinal auto st = M.findWithDefault [] st (finals auto)