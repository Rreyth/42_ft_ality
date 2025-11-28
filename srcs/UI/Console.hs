module UI.Console
    ( displayMapping
    ) where

import qualified Data.Map as Map
import Input.Keyboard
import Utils.Types

displayMapping :: KeyMapping -> IO ()
displayMapping keymap = do
        putStrLn "Key mappings:"
        mapM_ printOne (Map.toList keymap)
        putStrLn $ replicate 70 '-'
    where
        printOne (k, input) =
            putStrLn (k : " -> " ++ show input)