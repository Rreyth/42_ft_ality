module Input.Keyboard (KeyMap, buildKeyMap, lookupToken) where

import qualified Data.Map as M

type Key = String
type Token = String
type KeyMap = M.Map Key Token

buildKeyMap :: [Token] -> KeyMap
buildKeyMap = undefined -- TODO

lookupToken :: KeyMap -> Key -> Maybe Token
lookupToken km k = M.lookup k km