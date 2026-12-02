{-# LANGUAGE OverloadedStrings #-}
import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, void)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as B
import Graphics.X11.Xlib
import Graphics.X11.Xlib.Extras
import System.Environment (lookupEnv)
import System.IO (hClose, hGetLine)
import System.Process
import System.Timeout (timeout)

waitFor :: String -> IO (Maybe a) -> IO a
waitFor label action = do
  result <- timeout 5000000 loop
  maybe (error ("timed out: " ++ label)) pure result
  where loop = action >>= maybe (threadDelay 20000 >> loop) pure

main :: IO ()
main = do
  display <- lookupEnv "DISPLAY"
  unless (display /= Nothing) $ error "DISPLAY must point to an isolated Xvfb server"
  executable <- maybe "xmoi3bar" id <$> lookupEnv "XMOI3BAR_BIN"
  bracket (openDisplay "") closeDisplay $ \d -> do
    let root = defaultRootWindow d
        screen = defaultScreen d
        width = fromIntegral (displayWidth d screen) :: Int
        height = fromIntegral (displayHeight d screen) :: Int
    (_, _, initialWindows) <- queryTree d root
    unless (null initialWindows) $ error "X server is not empty; use an isolated Xvfb server"
    state <- internAtom d "_XMOI3BAR_STATE" False
    names <- internAtom d "_NET_DESKTOP_NAMES" False
    current <- internAtom d "_NET_CURRENT_DESKTOP" False
    utf8 <- internAtom d "UTF8_STRING" False
    existing <- getWindowProperty8 d state root
    unless (existing == Nothing) $ error "workspace state already exists; use an isolated Xvfb server"
    selectInput d root substructureNotifyMask
    let cleanup (_, _, stderrPipe, p) = do
          terminateProcess p
          void (waitForProcess p)
          maybe (pure ()) (\h -> hClose h) stderrPipe
    bracket (createProcess (proc executable []) { std_err = CreatePipe }) cleanup $ \(_, _, err, _) -> do
      line <- timeout 5000000 (hGetLine (maybe (error "missing stderr") id err))
      unless (line == Just "waiting for _XMOI3BAR_STATE; enable xmoi3barLogHook") $ error ("unexpected startup message: " ++ show line)
      bar <- waitFor "bar window" $ do
        (_, _, windows) <- queryTree d root
        pure $ case windows of [w] -> Just w; _ -> Nothing
      changeProperty8 d root names utf8 propModeReplace (map (fromIntegral . fromEnum) "one\0\0three\0")
      let workspace = object ["name" .= ("three" :: String), "screen" .= (0 :: Int), "focused" .= True, "occupied" .= False, "urgent" .= False]
          geometry = object ["id" .= (0 :: Int), "x" .= (0 :: Int), "y" .= (0 :: Int), "width" .= width, "height" .= height]
          value = encode (object ["version" .= (1 :: Int), "workspaces" .= [workspace], "screens" .= [geometry]])
      changeProperty8 d root state utf8 propModeReplace (map fromIntegral (B.unpack value))
      sync d False
      let click = allocaXEvent $ \event -> do
            setEventType event buttonPress
            setKeyEvent event bar root 0 0 1 True
            sendEvent d bar False buttonPressMask event
            flush d
          receive = allocaXEvent $ \event -> do
            n <- pending d
            if n == 0 then pure Nothing else do
              nextEvent d event
              e <- getEvent event
              pure $ case e of
                ClientMessageEvent { ev_window = w, ev_message_type = a, ev_data = values }
                  | w == root && a == current -> Just values
                _ -> Nothing
      result <- waitFor "workspace click after state update" $ click >> threadDelay 50000 >> receive
      unless (take 1 result == [2]) $ error ("wrong desktop index: " ++ show result)
      putStrLn "X11 startup and workspace click passed"
