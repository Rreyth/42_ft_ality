module Automaton.Run
    ( Runtime(..)
    , ResetInfo(..)
    , initialRuntime
    , stepEvent
    ) where

import qualified Data.Map as Map

import Automaton.Types
import Utils.Types

-- Info on why we reset
data ResetInfo
    = NoReset
    | ResetRestarted Event  -- reset + restart recognizing with this event
    | ResetIgnored Event    -- reset + ignore this event
    deriving (Show, Eq)

-- Current state reading sequence
data Runtime = Runtime
    { rtState   :: State    -- current automaton state
    , rtSeq     :: [Event]  -- event sequence to get to current state
    } deriving (Show)

-- Automaton starting point
initialRuntime :: Automaton -> Runtime
initialRuntime autom = Runtime
    { rtState   = start autom
    , rtSeq     = []
    }

stepEvent :: Automaton -> Runtime -> Event -> (Runtime, [MoveName], ResetInfo)
stepEvent autom runtime ev =
    let trans       = transitions autom
        finalsMap   = finals autom
        startState  = start autom
        currentSt   = rtState runtime
        currentSeq  = rtSeq runtime
    in case Map.lookup (currentSt, ev) trans of
        -- existing transition -> add event and keep running
        Just nextSt ->
            let newSeq  = currentSeq ++ [ev]
                newRun  = Runtime nextSt newSeq
                moves   = Map.findWithDefault [] nextSt finalsMap
            in (newRun, moves, NoReset)

        -- no transition -> reset
        Nothing ->
            case Map.lookup (startState, ev) trans of
                -- transition existing on starting point -> reset with this event
                Just nextSt ->
                    let newSeq  = [ev]
                        newRun  = Runtime nextSt newSeq
                        moves   = Map.findWithDefault [] nextSt finalsMap
                    in (newRun, moves, ResetRestarted ev)

                -- no transition from the starting point -> reset ignoring this event
                Nothing ->
                    let newRun  = Runtime startState []
                        moves   = []
                    in (newRun, moves, ResetIgnored ev)
