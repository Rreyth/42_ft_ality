module UI.Console
    ( displayMapping
    , renderConsole
    ) where

import Data.IORef
import Control.Monad (when)
import qualified Data.Map as Map
import Input.Keyboard
import Utils.Types
import Utils.Helpers
import Automaton.Run

displayMapping :: KeyMapping -> IO ()
displayMapping keymap = do
        putStrLn "Key mappings:"
        mapM_ printOne (Map.toList keymap)
        putStrLn $ replicate 70 '-'
    where
        printOne (k, input) =
            putStrLn (k : " -> " ++ show input)


-- Console output

renderConsole :: Runtime -> [MoveName] -> Bool -> IORef [Event] -> IO ()
renderConsole rt moves didRestart lastSeqRef = do

    let seqNow = rtSeq rt

    seqPrev <- readIORef lastSeqRef

    let shouldPrintSeq =
            didRestart || (not (null seqNow) && seqNow /= seqPrev)

    when shouldPrintSeq $ do
        putStrLn ("Seq: " ++ prettySequence seqNow)

    writeIORef lastSeqRef seqNow

    mapM_ putStrLn moves