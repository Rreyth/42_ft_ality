module Utils.Types where

import qualified Data.Set as Set
import qualified Data.Map as Map

type State = Int
type MoveName = String
type Key = Char

data Input
    = Dir Direction
    | Btn Button
    deriving (Eq, Ord, Show)

data Direction = U | D | F | B | UF | UB | DF | DB
    deriving (Eq, Ord, Show)

data Button = FP | FK | BP | BK | FS | TH | BL | KA
    deriving (Eq, Ord, Show)

data Event
    = Press Input
    | Hold Input
    | Combo [Input]
    deriving (Eq, Ord, Show)

-- rule = move (event sequence) -> name
data Rule = Rule [Event] MoveName
    deriving (Show)

data Grammar = Grammar
    { rules     :: [Rule]
    , alphabet  :: Set.Set Input
    , keymap    :: Map.Map Input Key
    }
