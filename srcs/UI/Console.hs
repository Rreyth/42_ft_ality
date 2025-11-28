module UI.Console
    ( displayMapping
    , runConsole
    ) where

import System.IO
import qualified Data.Map as Map
import Input.Keyboard
import Utils.Types
import Utils.Helpers
import Automaton.Types
import Automaton.Run

displayMapping :: KeyMapping -> IO ()
displayMapping keymap = do
        putStrLn "Key mappings:"
        mapM_ printOne (Map.toList keymap)
        putStrLn $ replicate 70 '-'
    where
        printOne (k, input) =
            putStrLn (k : " -> " ++ show input)


-- Console mod -> simple run for testing purpose
runConsole :: Automaton -> KeyMapping -> IO ()
runConsole autom keymap = do
    hSetBuffering stdin NoBuffering
    hSetEcho stdin False

    putStrLn "--- Console mod ---"
    putStrLn "Press a key (ESC to quit)\n"

    loop (initialRuntime autom)
    where
        loop rt = do
            c <- getChar
            if c == '\n' then loop rt
            else if c == '\ESC' then do -- TODO -> test on linux
                putStrLn "\nExit."
            else
                case Map.lookup c keymap of
                    Nothing -> do
                        putStrLn $ "Unrecognized input: " ++ show c
                        loop rt

                    Just input -> do
                        let ev = Press input
                        let (rt', moves, resetInfo) = stepEvent autom rt ev

                        case resetInfo of
                            NoReset -> return ()
                            ResetRestarted e ->
                                putStrLn $ "Reset: new sequence start with "
                                        ++ prettyEvent e
                            ResetIgnored e ->
                                putStrLn $ "Reset: ignored input "
                                        ++ prettyEvent e

                        putStrLn $ "Sequence: " ++ prettySequence (rtSeq rt')

                        if null moves
                            then return ()
                            else mapM_ putStrLn moves

                        loop rt'
