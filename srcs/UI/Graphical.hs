{-# LANGUAGE OverloadedStrings #-}

module UI.Graphical
    ( runSDL
    ) where

import qualified SDL
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Control.Concurrent (threadDelay)
import Control.Monad (when)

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
        | (input, c) <- Map.toList km
        , charToScancode c /= SDL.ScancodeUnknown
        ]

charToScancode :: Char -> SDL.Scancode
charToScancode c =
    case toLower c of

        -- Letters a–z
        'a' -> SDL.ScancodeA
        'b' -> SDL.ScancodeB
        'c' -> SDL.ScancodeC
        'd' -> SDL.ScancodeD
        'e' -> SDL.ScancodeE
        'f' -> SDL.ScancodeF
        'g' -> SDL.ScancodeG
        'h' -> SDL.ScancodeH
        'i' -> SDL.ScancodeI
        'j' -> SDL.ScancodeJ
        'k' -> SDL.ScancodeK
        'l' -> SDL.ScancodeL
        'm' -> SDL.ScancodeM
        'n' -> SDL.ScancodeN
        'o' -> SDL.ScancodeO
        'p' -> SDL.ScancodeP
        'q' -> SDL.ScancodeQ
        'r' -> SDL.ScancodeR
        's' -> SDL.ScancodeS
        't' -> SDL.ScancodeT
        'u' -> SDL.ScancodeU
        'v' -> SDL.ScancodeV
        'w' -> SDL.ScancodeW
        'x' -> SDL.ScancodeX
        'y' -> SDL.ScancodeY
        'z' -> SDL.ScancodeZ

        -- Numbers 0–9
        '0' -> SDL.Scancode0
        '1' -> SDL.Scancode1
        '2' -> SDL.Scancode2
        '3' -> SDL.Scancode3
        '4' -> SDL.Scancode4
        '5' -> SDL.Scancode5
        '6' -> SDL.Scancode6
        '7' -> SDL.Scancode7
        '8' -> SDL.Scancode8
        '9' -> SDL.Scancode9

        -- Arrow keys
        '<' -> SDL.ScancodeLeft
        '>' -> SDL.ScancodeRight
        '^' -> SDL.ScancodeUp
        'v' -> SDL.ScancodeDown

        -- Otherwise
        _   -> SDL.ScancodeUnknown
    where
        toLower ch =    if ch >= 'A' && ch <= 'Z'
                        then toEnum (fromEnum ch + 32)
                        else ch

lookupInputSDL :: SDLKeyMapping -> SDL.Scancode -> Maybe Input
lookupInputSDL = Map.lookup


-- Keyboard State (for Press/Hold detection)

data KeyState = KeyState
    { ksPrev :: Set SDL.Scancode
    , ksCurr :: Set SDL.Scancode
    }

emptyState :: KeyState
emptyState = KeyState Set.empty Set.empty


-- Extract Events (Press, Hold, Combo)

extractEvents :: SDLKeyMapping -> KeyState -> [Event]
extractEvents sdlmap (KeyState prev curr) =
    let pressesSC = curr `Set.difference` prev
        holdsSC   = curr `Set.intersection` prev

        pressInputs = mapMaybe (lookupInputSDL sdlmap) (Set.toList pressesSC)
        holdInputs  = mapMaybe (lookupInputSDL sdlmap) (Set.toList holdsSC)

    in case pressInputs of
        ins | length ins >= 2 -> [Combo ins]
        [i] -> [Press i] ++ map Hold holdInputs
        []  -> map Hold holdInputs


-- Poll SDL keyboard state

pollKeyState :: KeyState -> IO (KeyState, [SDL.Event])
pollKeyState ks = do
    events <- SDL.pollEvents
    keyboard <- SDL.getKeyboardState
    let pressed = Set.fromList
            [ sc
            | (sc, True) <- Map.toList keyboard
            ]
    return ( ks { ksPrev = ksCurr ks, ksCurr = pressed }
           , events
           )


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


-- SDL Run

runSDL :: Automaton -> KeyMapping -> IO ()
runSDL autom km = do
    SDL.initialize [SDL.InitVideo]
    window <- SDL.createWindow "ft_ality" SDL.defaultWindow
    renderer <- SDL.createRenderer window (-1) SDL.defaultRenderer

    let sdlKm = makeSDLKeymap km
    let rt0   = initialRuntime autom

    loop renderer autom sdlKm rt0 emptyState False

    SDL.destroyRenderer renderer
    SDL.destroyWindow window
    SDL.quit


-- Loop : 25 FPS

loop :: SDL.Renderer -> Automaton -> SDLKeyMapping ->
        Runtime -> KeyState -> Bool -> IO ()
loop rnd autom sdlmap rt ks debug = do

    (ks', rawEvents) <- pollKeyState ks

    if isEscPressed rawEvents
    then return ()
    else do
        let debug' = if isF1Pressed rawEvents then not debug else debug

        let events = extractEvents sdlmap ks'

        (rt', moves) <- feedEvents autom rt events debug'

        renderConsole rnd rt' moves debug'

        threadDelay 40000

        loop rnd autom sdlmap rt' ks' debug'


-- Apply events to the automaton

feedEvents :: Automaton -> Runtime -> [Event] -> Bool -> IO (Runtime, [MoveName])
feedEvents autom rt [] _ = return (rt, [])
feedEvents autom rt (e:es) debug = do
    let (rt', moves, info) = stepEvent autom rt e
    when debug (putStrLn ("DEBUG: " ++ show info))
    (rtFinal, more) <- feedEvents autom rt' es debug
    return (rtFinal, moves ++ more)


-- Console output -- TODO replace with bonus

renderConsole :: SDL.Renderer -> Runtime -> [MoveName] -> Bool -> IO ()
renderConsole _ rt moves _ = do
    putStrLn ("Seq : " ++ prettySequence (rtSeq rt))
    mapM_ putStrLn moves
