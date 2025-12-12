{-# LANGUAGE OverloadedStrings #-}

module UI.Graphical
    ( runSDL
    ) where

import qualified SDL
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import Data.List (sort)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.IORef
import Data.Char (toLower)
import Data.Word (Word32)

import Automaton.Run
import Automaton.Types
import Utils.Types
import Utils.Helpers
import Input.Keyboard


-- SDL Key Mapping : Scancode → Input

type SDLKeyMapping = Map SDL.Scancode Input

-- Convert KeyMapping (Input → Char) into SDLKeyMapping (Scancode → Input)
makeSDLKeymap :: KeyMapping -> SDLKeyMapping
makeSDLKeymap km =
    Map.fromList
        [ (charToScancode c, input)
        | (c, input) <- Map.toList km
        , charToScancode c /= SDL.ScancodeUnknown
        ]

charToScancode :: Char -> SDL.Scancode
charToScancode c =
    case toLower c of

        -- Letters a–z
        'a' -> SDL.ScancodeA;   'b' -> SDL.ScancodeB;   'c' -> SDL.ScancodeC
        'd' -> SDL.ScancodeD;   'e' -> SDL.ScancodeE;   'f' -> SDL.ScancodeF
        'g' -> SDL.ScancodeG;   'h' -> SDL.ScancodeH;   'i' -> SDL.ScancodeI
        'j' -> SDL.ScancodeJ;   'k' -> SDL.ScancodeK;   'l' -> SDL.ScancodeL
        'm' -> SDL.ScancodeM;   'n' -> SDL.ScancodeN;   'o' -> SDL.ScancodeO
        'p' -> SDL.ScancodeP;   'q' -> SDL.ScancodeQ;   'r' -> SDL.ScancodeR
        's' -> SDL.ScancodeS;   't' -> SDL.ScancodeT;   'u' -> SDL.ScancodeU
        'v' -> SDL.ScancodeV;   'w' -> SDL.ScancodeW;   'x' -> SDL.ScancodeX
        'y' -> SDL.ScancodeY;   'z' -> SDL.ScancodeZ

        -- Numbers 0–9
        '0' -> SDL.Scancode0;   '1' -> SDL.Scancode1;   '2' -> SDL.Scancode2
        '3' -> SDL.Scancode3;   '4' -> SDL.Scancode4;   '5' -> SDL.Scancode5
        '6' -> SDL.Scancode6;   '7' -> SDL.Scancode7;   '8' -> SDL.Scancode8
        '9' -> SDL.Scancode9

        -- Arrow keys --TODO find symbol ?
--        '<' -> SDL.ScancodeLeft
--        '>' -> SDL.ScancodeRight
--        '^' -> SDL.ScancodeUp
--        'v' -> SDL.ScancodeDown

        -- Otherwise
        _   -> SDL.ScancodeUnknown

lookupInputSDL :: SDLKeyMapping -> SDL.Scancode -> Maybe Input
lookupInputSDL mp sc = Map.lookup sc mp


-- Keyboard State (for Press/Hold detection)
data LogicalInput
    = LNone
    | LSimple Input
    | LCombo [Input]
    deriving (Eq, Show)

data KeyState = KeyState
    { ksPrevSc  :: Set SDL.Scancode
    , ksCurrSc  :: Set SDL.Scancode
    , ksLogical :: LogicalInput
    , ksFrames  :: Int
    }

emptyState :: KeyState
emptyState = KeyState Set.empty Set.empty LNone 0


-- Extract Events (Press, Hold, Combo)

extractEvents :: SDLKeyMapping -> KeyState -> (KeyState, [Event])
extractEvents sdlmap ks =
    let currInputsSet   = inputsFromScancodes sdlmap (ksCurrSc ks)
        inputs          = Set.toList currInputsSet

        newLogical =
            case inputs of
                []  -> LNone
                [i] -> LSimple i
                xs  -> LCombo (sort xs)

        oldLogical = ksLogical ks
        sameLogical = newLogical == oldLogical

        holdDelay = 4
    in
        case (sameLogical, newLogical) of
            (True, LSimple i) ->
                let frames' = ksFrames ks + 1
                    ks' = ks { ksLogical = newLogical, ksFrames = frames' }
                in
                    if frames' >= holdDelay
                        then (ks', [Hold i])
                        else (ks', [])

            (True, _) ->
                let ks' = ks { ksLogical = newLogical }
                in (ks', [])

            (False, _) ->
                let
                    ks' = ks { ksLogical = newLogical, ksFrames = 0 }
                    ev =
                        case newLogical of
                            LNone       -> []
                            LSimple i   -> [Press i]
                            LCombo xs   -> [Combo xs]
                in
                    (ks', ev)


inputsFromScancodes :: SDLKeyMapping -> Set SDL.Scancode -> Set Input
inputsFromScancodes sdlmap scancodes =
    let inputs = mapMaybe (lookupInputSDL sdlmap) (Set.toList scancodes)
        (dirs, btns) = partitionInputs inputs
        mDir = computeDirection dirs
        dirInputs = maybe Set.empty (Set.singleton . Dir) mDir
        btnInputs = Set.fromList (map Btn btns)
    in dirInputs `Set.union` btnInputs


partitionInputs :: [Input] -> ([Direction], [Button])
partitionInputs =
        foldr step ([], [])
    where
        step (Dir d) (ds, bs) = (d : ds, bs)
        step (Btn b) (ds, bs) = (ds, b : bs)


computeDirection :: [Direction] -> Maybe Direction
computeDirection dirs =
    let u = U `elem` dirs
        d = D `elem` dirs
        f = F `elem` dirs
        b = B `elem` dirs

        vert = case (u, d) of
            (True, False)   -> Just U
            (False, True)   -> Just D
            _               -> Nothing

        hori = case (f, b) of
            (True, False)   -> Just F
            (False, True)   -> Just B
            _               -> Nothing

    in case (vert, hori) of
        (Just U, Just F)    -> Just UF
        (Just U, Just B)    -> Just UB
        (Just D, Just F)    -> Just DF
        (Just D, Just B)    -> Just DB
        (Just v, Nothing)   -> Just v
        (Nothing, Just h)   -> Just h
        _                   -> Nothing



-- Poll SDL keyboard state

pollKeyState :: [SDL.Scancode] -> KeyState -> IO (KeyState, [SDL.Event])
pollKeyState interesting ks = do
    events <- SDL.pollEvents
    keyboard <- SDL.getKeyboardState
    let basePressed = Set.fromList
            [ sc
            | sc <- interesting
            , keyboard sc
            ]

        lostFocus = any isFocusLostEvent events

        pressed =
            if lostFocus
                then Set.empty
                else basePressed

        ks' = KeyState
                { ksPrevSc  = ksCurrSc ks
                , ksCurrSc  = pressed
                , ksLogical = ksLogical ks
                , ksFrames  = ksFrames ks
                }

    return (ks', events)

-- Focus loss detection

isFocusLostEvent :: SDL.Event -> Bool
isFocusLostEvent (SDL.Event _ (SDL.WindowLostKeyboardFocusEvent _)) = True
isFocusLostEvent _                                                  = False


-- System keys (ESC, F1)

isEscPressed :: [SDL.Event] -> Bool
isEscPressed events =
        any isEsc events
    where
        isEsc (SDL.Event _ (SDL.KeyboardEvent (SDL.KeyboardEventData _ SDL.Pressed _ keysym))) =
            SDL.keysymScancode keysym == SDL.ScancodeEscape
        isEsc _ = False

isF1Pressed :: [SDL.Event] -> Bool
isF1Pressed events =
        any isF1 events
    where
        isF1 (SDL.Event _ (SDL.KeyboardEvent (SDL.KeyboardEventData _ SDL.Pressed _ keysym))) =
            SDL.keysymScancode keysym == SDL.ScancodeF1
        isF1 _ = False


-- quit using cross

hasQuitEvent :: [SDL.Event] -> Bool
hasQuitEvent =
        any isQuit
    where
        isQuit (SDL.Event _ SDL.QuitEvent)              = True
        isQuit (SDL.Event _ (SDL.WindowClosedEvent _))  = True
        isQuit _                                        = False


-- SDL Run

runSDL :: Automaton -> KeyMapping -> IO ()
runSDL autom km = do
    SDL.initialize [SDL.InitVideo]
    window <- SDL.createWindow "ft_ality" SDL.defaultWindow
    renderer <- SDL.createRenderer window (-1) SDL.defaultRenderer

    lastSeqRef <- newIORef []
    let sdlKm = makeSDLKeymap km
    let rt0   = initialRuntime autom

    loop renderer autom sdlKm rt0 emptyState False lastSeqRef

    SDL.destroyRenderer renderer
    SDL.destroyWindow window
    SDL.quit


-- Loop : 25 FPS

loop :: SDL.Renderer -> Automaton -> SDLKeyMapping ->
        Runtime -> KeyState -> Bool -> IORef [Event] -> IO ()
loop rnd autom sdlmap rt ks debug lastSeqRef = do
    startTicks <- SDL.ticks

    (ks', rawEvents) <- pollKeyState (Map.keys sdlmap) ks

    let wantQuit = isEscPressed rawEvents || hasQuitEvent rawEvents

    if wantQuit
    then return ()
    else do
        let debug' = if isF1Pressed rawEvents then not debug else debug

        let (ks'', events) = extractEvents sdlmap ks'

        (rt', moves) <- feedEvents autom rt events debug'

        renderConsole rnd rt' moves debug' lastSeqRef

        -- frame pacing
        endTicks <- SDL.ticks
        let frameMs     = endTicks - startTicks
            targetMS    = 66 :: Word32 -- 66 MS ± = 15 fps
        when (frameMs < targetMS) $
            threadDelay (fromIntegral ((targetMS - frameMs) * 1000))

        loop rnd autom sdlmap rt' ks'' debug' lastSeqRef


-- Apply events to the automaton

feedEvents :: Automaton -> Runtime -> [Event] -> Bool -> IO (Runtime, [MoveName])
feedEvents _ rt [] _ = return (rt, [])
feedEvents autom rt (e:es) debug = do
    let (rt', moves, resetInfo) = stepEvent autom rt e

    case resetInfo of
        NoReset -> pure ()
        ResetRestarted ev   -> putStrLn $ "Reset: new sequence start with " ++ prettyEvent ev
        ResetIgnored ev     -> putStrLn $ "Reset: ignored input " ++ prettyEvent ev

    when debug (putStrLn ("DEBUG: " ++ show resetInfo))
    (rtFinal, more) <- feedEvents autom rt' es debug
    return (rtFinal, moves ++ more)


-- Console output -- TODO replace with bonus

renderConsole :: SDL.Renderer -> Runtime -> [MoveName] -> Bool -> IORef [Event] -> IO ()
renderConsole _ rt moves _ lastSeqRef = do

    let seqNow = rtSeq rt
        forceSeq =
            case moves of
                ("Reset":_) -> True
                _           -> False

    seqPrev <- readIORef lastSeqRef

    let shouldPrintSeq =
            (not (null seqNow) && seqNow /= seqPrev) || forceSeq

    when shouldPrintSeq $ do
        putStrLn ("Seq: " ++ prettySequence seqNow)

    writeIORef lastSeqRef seqNow

    mapM_ putStrLn moves
