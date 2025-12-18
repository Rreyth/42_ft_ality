{-# LANGUAGE OverloadedStrings #-}

module UI.Graphical
    ( runSDL
    ) where

import qualified SDL
import qualified SDL.Input.GameController as GC
import qualified SDL.Internal.Types as SDLTypes
import qualified SDL.Font as TTF
import qualified Data.Vector as V
import Linear.V4 (V4(..))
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
import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt)
import qualified Data.Text as Text
import System.Directory (doesFileExist)
import Data.StateVar (($=))
import Unsafe.Coerce (unsafeCoerce)

import Automaton.Run
import Automaton.Types
import Utils.Types
import Utils.Helpers
import Input.Keyboard
import Debug.Debug (debugLines)
import UI.Console (renderConsole)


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

data PadState = PadState
    { psCurr    :: Set Input
    , psLogical :: LogicalInput
    , psFrames  :: Int
    }

data UIState = UIState
    { uiKeymap  :: [String]
    , uiSeq     :: String
    , uiMoves   :: [String]
    , uiDebug   :: [String]
    }

emptyState :: KeyState
emptyState = KeyState Set.empty Set.empty LNone 0

emptyPadState :: PadState
emptyPadState = PadState Set.empty LNone 0

-- Extract Events (Press, Hold, Combo)

extractEvents :: SDLKeyMapping -> KeyState -> (KeyState, [Event])
extractEvents sdlmap ks =
    let currInputs =
            inputsFromScancodes sdlmap (ksCurrSc ks)

        (logical', frames', evs) =
            extractLogicalEvents currInputs (ksLogical ks) (ksFrames ks)

        ks' = ks { ksLogical = logical', ksFrames = frames' }
    in
        (ks', evs)


extractLogicalEvents :: Set Input -> LogicalInput -> Int -> (LogicalInput, Int, [Event])
extractLogicalEvents currInputs oldLogical frames =
    let inputs = Set.toList currInputs
        newLogical =
            case inputs of
                []  -> LNone
                [i] -> LSimple i
                xs  -> LCombo (sort xs)

        sameLogical = newLogical == oldLogical
        holdDelay = 4
    in
        case (sameLogical, newLogical) of
            (True, LSimple i) ->
                let frames' = frames + 1
                in if frames' >= holdDelay
                        then (newLogical, frames', [Hold i])
                        else (newLogical, frames', [])

            (True, _) ->
                (newLogical, frames, [])

            (False, _) ->
                let ev =
                        case newLogical of
                            LNone     -> []
                            LSimple i -> [Press i]
                            LCombo xs -> [Combo xs]
                in (newLogical, 0, ev)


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

-- Poll controller

pollControllerInput :: Set Input -> [SDL.Event] -> Set Input
pollControllerInput prev evs =
        foldl handleEvent prev evs
    where
        handleEvent acc ev =
            case SDL.eventPayload ev of

                -- Btns
                SDL.ControllerButtonEvent e ->
                    let pressed =
                            SDL.controllerButtonEventState e
                                == GC.ControllerButtonPressed
                        btn = SDL.controllerButtonEventButton e
                        input =
                            case btn of
                                GC.ControllerButtonA -> Just (Btn FK)
                                GC.ControllerButtonB -> Just (Btn BK)
                                GC.ControllerButtonX -> Just (Btn FP)
                                GC.ControllerButtonY -> Just (Btn BP)
                                GC.ControllerButtonLeftShoulder  -> Just (Btn TH)
                                GC.ControllerButtonRightShoulder -> Just (Btn KA)
                                GC.ControllerButtonDpadUp    -> Just (Dir U)
                                GC.ControllerButtonDpadDown  -> Just (Dir D)
                                GC.ControllerButtonDpadLeft  -> Just (Dir B)
                                GC.ControllerButtonDpadRight -> Just (Dir F)
                                _ -> Nothing
                    in case input of
                        Just i | pressed -> Set.insert i acc
                               | otherwise -> Set.delete i acc
                        Nothing -> acc

                -- Axis
                SDL.ControllerAxisEvent e ->
                    let axis = SDL.controllerAxisEventAxis e
                        val  = SDL.controllerAxisEventValue e
                        dead = 8000
                    in case axis of
                        GC.ControllerAxisTriggerLeft
                            | val > dead  -> Set.insert (Btn FS) acc
                            | otherwise  -> Set.delete (Btn FS) acc
                        GC.ControllerAxisTriggerRight
                            | val > dead  -> Set.insert (Btn BL) acc
                            | otherwise  -> Set.delete (Btn BL) acc
                        _ -> acc

                _ -> acc


updatePadState :: PadState -> Set Input -> (PadState, [Event])
updatePadState ps inputs =
    let (logical', frames', evs) =
            extractLogicalEvents inputs (psLogical ps) (psFrames ps)
    in
        ( PadState inputs logical' frames'
        , evs
        )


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
    SDL.initialize [SDL.InitVideo, SDL.InitGameController]
    let win = SDL.defaultWindow
            { SDL.windowMode    = SDL.FullscreenDesktop
            }
    window <- SDL.createWindow "ft_ality" win
    renderer <- SDL.createRenderer window (-1) SDL.defaultRenderer

    ctrls <- GC.availableControllers
    controller <-
         if V.null ctrls
             then pure Nothing
             else Just <$> GC.openController (V.head ctrls)

    TTF.initialize
    fontPath <- checkFontPath
    font <- TTF.load fontPath 16

    let keymapLines =
            [ c : " -> " ++ show input
            | (c, input) <- Map.toList km
            ]

    lastSeqRef <- newIORef []
    let sdlKm = makeSDLKeymap km
    let rt0   = initialRuntime autom

    let ui0 = UIState keymapLines "" [] []

    loop renderer font autom sdlKm controller
        rt0 emptyState emptyPadState False lastSeqRef ui0

    maybe (pure ()) GC.closeController controller
    SDL.destroyRenderer renderer
    SDL.destroyWindow window
    TTF.free font
    TTF.quit
    SDL.quit


-- Loop : 25 FPS

loop :: SDL.Renderer -> TTF.Font
     -> Automaton -> SDLKeyMapping -> Maybe SDLTypes.GameController
     -> Runtime -> KeyState -> PadState -> Bool
     -> IORef [Event] -> UIState
     -> IO ()
loop rnd font autom sdlmap mCtrl
    rt ks ps debug lastSeqRef ui = do

    startTicks <- SDL.ticks

    (ks', rawEvents) <- pollKeyState (Map.keys sdlmap) ks

    let wantQuit = isEscPressed rawEvents || hasQuitEvent rawEvents

    if wantQuit
    then return ()
    else do
        let debug' =
                if isF1Pressed rawEvents
                    then not debug
                    else debug

        -- keyboard
        let (ks'', kbEvents) = extractEvents sdlmap ks'

        -- controller
        let padInputs = pollControllerInput (psCurr ps) rawEvents
        let (ps'', padEvents) = updatePadState ps padInputs

        let events = kbEvents ++ padEvents

        (rt', moves, didRestart, dbgLines) <-
            feedEvents autom rt events debug'

        -- Console
        renderConsole rt' moves didRestart lastSeqRef

        -- SDL HUD
        let ui' =
                ui
                    { uiKeymap = uiKeymap ui
                    , uiSeq   = "Seq: " ++ prettySequence (rtSeq rt')
                    , uiMoves =
                        if not (null moves)
                            then moves
                            else if not (null events)
                                then []
                                else uiMoves ui
                    , uiDebug =
                        if not debug'
                            then []
                            else if not (null dbgLines)
                                then dbgLines
                                else if not (null events)
                                    then []
                                    else uiDebug ui
                    }

        renderUI rnd font ui'

        -- frame pacing
        endTicks <- SDL.ticks
        let frameMs  = endTicks - startTicks
            targetMS = 66 :: Word32 -- 66 MS ± = 15 fps
        when (frameMs < targetMS) $
            threadDelay (fromIntegral ((targetMS - frameMs) * 1000))

        loop rnd font autom sdlmap mCtrl
            rt' ks'' ps'' debug' lastSeqRef ui'


-- Apply events to the automaton

feedEvents :: Automaton -> Runtime -> [Event] -> Bool -> IO (Runtime, [MoveName], Bool, [String])
feedEvents _ rt [] _ = return (rt, [], False, [])
feedEvents autom rt (e:es) debug = do
    let (rt', moves, resetInfo) = stepEvent autom rt e

    let didRestart =
            case resetInfo of
                ResetRestarted _    -> True
                _                   -> False

    let dbg = if debug then debugLines rt e rt' moves resetInfo else []
    when debug $
        mapM_ putStrLn dbg

    (rtFinal, moreMoves, moreRestart, moreDbg) <- feedEvents autom rt' es debug
    return (rtFinal, moves ++ moreMoves, didRestart || moreRestart, dbg ++ moreDbg)


-- SDL visual output

checkFontPath :: IO FilePath
checkFontPath = do
    let path = "assets/font.ttf"
    exists <- doesFileExist path
    if exists
        then pure path
        else error $
            "Font not found: " ++ path


drawText :: SDL.Renderer -> TTF.Font -> (CInt, CInt) -> String -> IO ()
drawText renderer font (x, y) s = do
    surface0 <- TTF.blended
                  font
                  (coerceColor (V4 255 255 255 255))
                  (Text.pack s)
    let surface = coerceSurface surface0
    texture <- SDL.createTextureFromSurface renderer surface
    SDL.freeSurface surface

    SDL.TextureInfo _ _ w h <- SDL.queryTexture texture
    let dst =
            SDL.Rectangle
                (SDL.P (SDL.V2 x y))
                (SDL.V2 (fromIntegral w) (fromIntegral h))

    SDL.copy renderer texture Nothing (Just dst)
    SDL.destroyTexture texture


renderUI :: SDL.Renderer -> TTF.Font -> UIState -> IO ()
renderUI renderer font ui = do
        SDL.rendererDrawColor renderer $= V4 0 0 0 255
        SDL.clear renderer

        let padKeymap = formatPadKeys

        -- Layout
        drawBlock   10      10  "Key Mapping"       (uiKeymap ui)
        drawBlock   300     10  "Gamepad Mapping"   padKeymap
        drawBlock   660     10  "Sequence"          [uiSeq ui]
        drawBlock   660     70  "Moves"             (uiMoves ui)
        drawBlock   1320    10  "Debug (F1)"        (uiDebug ui)

        SDL.present renderer
    where
        lineH = 18 :: CInt

        drawBlock :: CInt -> CInt -> String -> [String] -> IO ()
        drawBlock x y title ls = do
            drawText renderer font (x, y) title
            let y0 = y + lineH + 4
            mapM_   (\(i, l) -> drawText renderer font (x, y0 + fromIntegral i * lineH) l)
                    (zip [(0::Int)..] (filter (not . null) ls))


formatPadKeys :: [String]
formatPadKeys =
    [ "up      -> Dir U"
    , "down -> Dir D"
    , "left     -> Dir B"
    , "right   -> Dir F"
    , "A        -> Btn FK"
    , "B        -> Btn BK"
    , "X        -> Btn FP"
    , "Y        -> Btn BP"
    , "LB      -> Btn TH"
    , "LT      -> Btn FS"
    , "RB      -> Btn KA"
    , "RT      -> Btn BL"
    ]


coerceSurface :: a -> b
coerceSurface = unsafeCoerce

coerceColor :: V4 Word8 -> TTF.Color
coerceColor = unsafeCoerce