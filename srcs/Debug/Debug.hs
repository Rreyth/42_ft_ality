module Debug.Debug
    ( debugStep
    ) where

import Automaton.Run
import Utils.Helpers
import Utils.Types

debugStep :: Runtime -> Event -> Runtime -> [MoveName] -> ResetInfo -> IO ()
debugStep rtBefore ev rtAfter moves resetInfo = do
    putStrLn "[DEBUG]"

    case resetInfo of
        NoReset ->
            putStrLn $
                "State " ++ show (rtState rtBefore)
                ++ " --" ++ prettyEvent ev ++ "--> "
                ++ "State " ++ show (rtState rtAfter)

        ResetRestarted e -> do
            putStrLn $
                "State " ++ show (rtState rtBefore)
                ++ " --" ++ prettyEvent e ++ "--> RESET (restart)"

            putStrLn $
                "State 0 --" ++ prettyEvent e ++ "--> "
                ++ "State " ++ show (rtState rtAfter)

        ResetIgnored e ->
            putStrLn $
                "State " ++ show (rtState rtBefore)
                ++ " --" ++ prettyEvent e ++ "--> RESET (ignored)"

    case moves of
        []  -> putStrLn "(no rule found)"
        _   -> do
            putStrLn "Found end state for:"
            mapM_ (\m -> putStrLn ("\t- " ++ m)) moves

    putStrLn ""