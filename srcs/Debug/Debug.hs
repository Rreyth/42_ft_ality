module Debug.Debug
    ( debugStep
    , debugLines
    ) where

import Automaton.Run
import Utils.Helpers
import Utils.Types

debugLines :: Runtime -> Event -> Runtime -> [MoveName] -> ResetInfo -> [String]
debugLines rtBefore ev rtAfter moves resetInfo =
        ["[DEBUG]"]
        ++ stepLines
        ++ ruleLines
        ++ [""]
    where
        stepLines =
            case resetInfo of
                NoReset ->
                    [   "State " ++ show (rtState rtBefore)
                        ++ " --" ++ prettyEvent ev ++ "--> "
                        ++ "State " ++ show (rtState rtAfter)
                    ]

                ResetRestarted e ->
                    [   "State " ++ show (rtState rtBefore)
                        ++ " --" ++ prettyEvent e ++ "--> RESET (restart)"
                    ,   "State 0 --" ++ prettyEvent e ++ "--> "
                        ++ "State " ++ show (rtState rtAfter)
                    ]

                ResetIgnored e ->
                    [   "State " ++ show (rtState rtBefore)
                        ++ " --" ++ prettyEvent e ++ "--> RESET (ignored)"
                    ]

        ruleLines =
            case moves of
                []  -> ["(no rule found)"]
                _   -> "Found end state for:" : map (\m -> "  - " ++ m) moves

debugStep :: Runtime -> Event -> Runtime -> [MoveName] -> ResetInfo -> IO ()
debugStep a b c d e =
    mapM_ putStrLn (debugLines a b c d e)