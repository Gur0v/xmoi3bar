{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.ByteString as B
import Data.Bits
import Data.IORef
import Data.List (find, findIndex)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Foreign hiding (void)
import Foreign.C
import Graphics.X11.Xlib hiding (geometry)
import Graphics.X11.Xlib.Extras
import Graphics.X11.Xinerama
import qualified Graphics.X11.Xlib.Types as X
import qualified Protocol as P
import qualified Render as R
import System.Environment
import System.IO
import qualified Status as S
import Workspace (desktopIndex, screenFor, scrollVisible, shown)

data Surface
data Workspace = Workspace Text (Maybe Int) Bool Bool Bool

data Bar = Bar Window Rectangle (IORef (Maybe R.Layout))
data Input = XInput Event | StatusEvent S.Event

foreign import ccall unsafe "XInitThreads" xInitThreads :: IO CInt
foreign import ccall unsafe "cairo_xlib_surface_create" surfaceCreate :: Ptr X.Display -> Window -> Ptr X.Visual -> CInt -> CInt -> IO (Ptr Surface)
foreign import ccall unsafe "cairo_surface_destroy" surfaceDestroy :: Ptr Surface -> IO ()
foreign import ccall unsafe "cairo_create" cairoCreate :: Ptr Surface -> IO (Ptr R.Cairo)
foreign import ccall unsafe "cairo_destroy" cairoDestroy :: Ptr R.Cairo -> IO ()

height :: Int
height = 24

font :: Text
font = "MesloLGS Nerd Font 9"

parseState :: B.ByteString -> Maybe ([Workspace], [(Int, (Int, Int, Int, Int))])
parseState bytes = decodeStrict' bytes >>= parseMaybe (withObject "state" $ \o -> do
  v <- o .: "version" :: Parser Int
  unless (v == 1) (fail "unsupported state version")
  values <- o .: "workspaces"
  workspaces <- forM values $ withObject "workspace" $ \w -> Workspace <$> w .: "name" <*> w .:? "screen" <*> w .: "focused" <*> w .: "occupied" <*> w .: "urgent"
  screens <- o .: "screens" >>= mapM (withObject "screen" $ \s -> (,) <$> s .: "id" <*> ((,,,) <$> s .: "x" <*> s .: "y" <*> s .: "width" <*> s .: "height"))
  pure (workspaces, screens))

geometry :: Rectangle -> (Int, Int, Int, Int)
geometry r = (fromIntegral (rect_x r), fromIntegral (rect_y r), fromIntegral (rect_width r), fromIntegral (rect_height r))

visibleWorkspace :: Int -> Workspace -> R.Workspace
visibleWorkspace screen (Workspace name onScreen focused _ urgent) = R.Workspace name $
  if urgent then R.Urgent else if focused then R.Focused else if onScreen == Just screen then R.Active else R.Inactive

main :: IO ()
main = do
  args <- getArgs
  command <- case args of
    [] -> pure Nothing
    ["--status-command", cmd] -> pure (Just cmd)
    _ -> ioError (userError "usage: xmoi3bar [--status-command COMMAND]")
  ok <- xInitThreads
  when (ok == 0) $ ioError (userError "XInitThreads failed")
  bracket (openDisplay "") closeDisplay $ \d -> do
    let root = defaultRootWindow d
        screen = defaultScreen d
    stateAtom <- internAtom d "_XMOI3BAR_STATE" False
    selectInput d root (propertyChangeMask .|. structureNotifyMask)
    initial <- getWindowProperty8 d stateAtom root
    when (isNothing (initial >>= parseState . B.pack . map fromIntegral)) $
      hPutStrLn stderr "waiting for _XMOI3BAR_STATE; enable xmoi3barLogHook"
    screens <- getScreenInfo d
    let geometries = if null screens then [Rectangle 0 0 (fromIntegral (displayWidth d screen)) (fromIntegral (displayHeight d screen))] else screens
    bars <- zipWithM (createBar d root) [0..] geometries
    let run action = maybe (action Nothing) (\cmd -> S.withStatus cmd (action . Just)) command
    run $ \status -> do
      queue <- newChan
      forM_ status $ \s -> void $ forkIO $ forever $ readChan (S.statusEvents s) >>= writeChan queue . StatusEvent
      _ <- forkIO $ allocaXEvent $ \e -> forever $ nextEvent d e >> getEvent e >>= writeChan queue . XInput
      workspaces <- newIORef []
      screenMap <- newIORef []
      blocks <- newIORef []
      clicks <- newIORef False
      let refresh = do
            value <- getWindowProperty8 d stateAtom root
            case value >>= parseState . B.pack . map fromIntegral of
              Just (ws, screens') -> writeIORef workspaces ws >> writeIORef screenMap screens'
              Nothing -> hPutStrLn stderr "invalid xmonad workspace state"
          redraw = do
            ws <- readIORef workspaces
            bs <- readIORef blocks
            screens' <- readIORef screenMap
            forM_ bars $ \bar@(Bar _ rect _) ->
              forM_ (screenFor (geometry rect) screens') $ \i ->
                renderBar d screen bar (map (visibleWorkspace i) (filter (\(Workspace _ s _ occupied _) -> shown s occupied) ws)) bs
            sync d False
          sendClick b r e = do
            enabled <- readIORef clicks
            when enabled $ do
              let fields = ["button" .= ev_button e, "x" .= (fromIntegral (ev_x_root e) :: Int), "y" .= (fromIntegral (ev_y_root e) :: Int),
                            "relative_x" .= (fromIntegral (ev_x e) - R.rectX r :: Int),
                            "relative_y" .= (fromIntegral (ev_y e) - R.rectY r :: Int),
                            "width" .= R.rectWidth r, "height" .= R.rectHeight r,
                            "output_x" .= (fromIntegral (ev_x e) :: Int), "output_y" .= (fromIntegral (ev_y e) :: Int),
                            "modifiers" .= [name | (mask, name) <- [(shiftMask, "Shift" :: Text), (lockMask, "Lock"), (controlMask, "Control"), (mod1Mask, "Mod1"), (mod2Mask, "Mod2"), (mod3Mask, "Mod3"), (mod4Mask, "Mod4"), (mod5Mask, "Mod5")], ev_state e .&. mask /= 0]]
                  named = maybe [] (\v -> ["name" .= v]) (R.blockName b) ++ maybe [] (\v -> ["instance" .= v]) (R.blockInstance b)
              forM_ status $ \s -> void $ S.sendClick s (P.encodeClick (object (fields ++ named)))
          switchWorkspace e name = do
            namesAtom <- internAtom d "_NET_DESKTOP_NAMES" False
            names <- getWindowProperty8 d namesAtom root
            let decoded = names >>= either (const Nothing) Just . T.decodeUtf8' . B.pack . map fromIntegral
            forM_ (decoded >>= desktopIndex name . T.splitOn "\0") $ \i -> do
              atom <- internAtom d "_NET_CURRENT_DESKTOP" False
              allocaXEvent $ \p -> do
                setEventType p clientMessage
                setClientMessageEvent' p root atom 32 [fromIntegral i, fromIntegral (ev_time e), 0, 0, 0]
                sendEvent d root False (substructureRedirectMask .|. substructureNotifyMask) p
                flush d
          handleX e = case e of
            PropertyEvent { ev_window = w, ev_atom = a } | w == root && a == stateAtom -> refresh >> redraw
            ExposeEvent { ev_count = 0 } -> redraw
            ButtonEvent { ev_event_type = t } | t == buttonPress ->
              case findIndex (\(Bar w _ _) -> w == ev_window e) bars of
                Nothing -> pure ()
                Just screenIndex -> do
                  let Bar _ rect ref = bars !! screenIndex
                  screens' <- readIORef screenMap
                  l <- readIORef ref
                  allWs <- readIORef workspaces
                  wantsClicks <- readIORef clicks
                  let hit = l >>= \x -> R.hitTest x (fromIntegral (ev_x e)) (fromIntegral (ev_y e))
                      current = screenFor (geometry rect) screens' >>= \screenId -> findIndex (\(Workspace _ s _ _ _) -> s == Just screenId) allWs
                      displayed = [i | (i, Workspace _ s _ occupied _) <- zip [0..] allWs, shown s occupied]
                      target = current >>= \i -> scrollVisible (fromIntegral (ev_button e)) i displayed
                  case hit of
                    Just (R.StatusHit b r) | wantsClicks -> sendClick b r e
                    _ | Just i <- target -> let Workspace name _ _ _ _ = allWs !! i in switchWorkspace e name
                    Just (R.WorkspaceHit ws _) | ev_button e == 1 -> switchWorkspace e (R.workspaceName ws)
                    _ -> pure ()
            _ -> pure ()
      refresh
      redraw
      forever $ readChan queue >>= \event -> case event of
        XInput e -> handleX e
        StatusEvent (S.Header h) -> writeIORef clicks (P.clickEvents h == Just True)
        StatusEvent S.Updated -> forM_ status $ \s -> S.takeUpdate s >>= mapM_ (\bs -> writeIORef blocks bs >> redraw)
        StatusEvent (S.Failed err) -> hPutStrLn stderr err >> writeIORef clicks False >> writeIORef blocks [] >> redraw
        StatusEvent S.Stopped -> writeIORef clicks False

createBar :: Display -> Window -> Int -> Rectangle -> IO Bar
createBar d root _ rect = do
  let x = rect_x rect; y = rect_y rect + fromIntegral (rect_height rect) - fromIntegral height; w = rect_width rect
      bottom = max 0 (fromIntegral (displayHeight d (defaultScreen d)) - fromIntegral y)
  win <- createSimpleWindow d root x y w (fromIntegral height) 0 0 0
  atom <- internAtom d "ATOM" False
  cardinal <- internAtom d "CARDINAL" False
  windowType <- internAtom d "_NET_WM_WINDOW_TYPE" False
  dock <- internAtom d "_NET_WM_WINDOW_TYPE_DOCK" False
  strut <- internAtom d "_NET_WM_STRUT_PARTIAL" False
  changeProperty32 d win windowType atom propModeReplace [fromIntegral dock]
  changeProperty32 d win strut cardinal propModeReplace $ map fromIntegral
    [0, 0, 0, bottom, 0, 0, 0, 0, 0, 0, fromIntegral x, fromIntegral x + fromIntegral w - 1 :: Int]
  selectInput d win (exposureMask .|. buttonPressMask)
  mapWindow d win
  lowerWindow d win
  Bar win rect <$> newIORef Nothing

renderBar :: Display -> ScreenNumber -> Bar -> [R.Workspace] -> [R.Block] -> IO ()
renderBar d screen (Bar win rect ref) ws bs = do
  let X.Display dp = d; X.Visual visual = defaultVisual d screen
      width = fromIntegral (rect_width rect)
  bracket (surfaceCreate dp win visual (fromIntegral width) (fromIntegral height)) surfaceDestroy $ \surface ->
    bracket (cairoCreate surface) cairoDestroy $ \cr -> do
      l <- R.layout cr font width height ws bs
      R.draw cr font l
      writeIORef ref (Just l)

