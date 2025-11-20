module UI.Console (displayMapping, displayMove) where

displayMapping :: [(String, String)] -> IO ()
displayMapping = mapM_ (\(k,t) -> putStrLn (k ++ " -> " ++ t))

displayMove :: String -> IO ()
displayMove move = putStrLn (move ++ " !!")