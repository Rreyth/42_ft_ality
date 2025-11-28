module Utils.Helpers
    ( prettyInput
    , prettyEvent
    , prettySequence
    ) where

import Utils.Types
import Data.List (intercalate)

prettyInput :: Input -> String
prettyInput (Dir d) = show d
prettyInput (Btn b) = show b

prettyEvent :: Event -> String
prettyEvent (Press i)       = "[" ++ prettyInput i ++ "]"
prettyEvent (Hold i)        = "[Hold " ++ prettyInput i ++ "]"
prettyEvent (Combo inputs)  = "[" ++ intercalate "+" (map prettyInput inputs) ++ "]"

prettySequence :: [Event] -> String
prettySequence evts = intercalate ", " (map prettyEvent evts)
