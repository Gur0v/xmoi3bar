{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Status (Status, Event(..), withStatus, statusEvents, takeUpdate, sendClick) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson (object, (.=))
import qualified Data.ByteString as B
import qualified Protocol as P
import qualified Render as R
import System.IO
import System.Posix.Signals (signalProcessGroup, sigKILL)
import System.Process

data Event = Header P.Header | Updated | Failed String | Stopped

data Status = Status
  { statusEvents :: Chan Event
  , updates :: MVar (Maybe [R.Block])
  , clicks :: MVar (Bool, [B.ByteString])
  , wake :: MVar ()
  }

withStatus :: String -> (Status -> IO a) -> IO a
withStatus command action = mask $ \restore -> do
  (Just input, Just output, _, process) <- createProcess (shell command)
    { std_in = CreatePipe, std_out = CreatePipe, create_group = True }
  pid <- getPid process
  let ignore io = io `catch` \(_ :: IOException) -> pure ()
      stopProcess = do
        forM_ pid $ \p -> ignore (signalProcessGroup sigKILL p)
        ignore (terminateProcess process)
      cleanup = do
        stopProcess
        void (waitForProcess process)
        ignore (hClose input)
        ignore (hClose output)
  flip finally cleanup $ do
    hSetBinaryMode input True
    hSetBuffering input NoBuffering
    hSetBinaryMode output True
    status <- Status <$> newChan <*> newMVar Nothing <*> newMVar (True, []) <*> newEmptyMVar
    readerThread <- forkIOWithUnmask $ \unmask -> unmask (reader status output stopProcess)
    writerThread <- forkIOWithUnmask $ \unmask -> unmask (writer status input)
    restore (action status) `finally` (stopProcess >> killThread readerThread >> killThread writerThread)

takeUpdate :: Status -> IO (Maybe [R.Block])
takeUpdate status = modifyMVar (updates status) $ \value -> pure (Nothing, value)

sendClick :: Status -> B.ByteString -> IO Bool
sendClick status bytes = modifyMVar (clicks status) $ \(open, pending) ->
  if not open then pure ((False, pending), False)
  else if length pending >= 64 then pure ((open, pending), False)
  else do
    void (tryPutMVar (wake status) ())
    pure ((open, pending ++ [bytes]), True)

writer :: Status -> Handle -> IO ()
writer status input = (go False `catch` \(_ :: IOException) -> pure ()) `finally`
  modifyMVar_ (clicks status) (const (pure (False, [])))
  where
    go sent = do
      takeMVar (wake status)
      batch <- modifyMVar (clicks status) $ \(open, pending) -> pure ((open, []), pending)
      sent' <- foldM (\first bytes -> B.hPut input ((if first then ",\n" else "[\n") <> bytes) >> pure True) sent batch
      go sent'

reader :: Status -> Handle -> IO () -> IO ()
reader status output stopProcess = do
  result <- (go P.statusDecoder `catch` \(e :: IOException) -> pure (Left (show e)))
    `finally` modifyMVar_ (clicks status) (const (pure (False, [])))
  case result of
    Left err -> stopProcess >> writeChan (statusEvents status) (Failed err)
    Right () -> writeChan (statusEvents status) Stopped
  where
    go decoder = do
      bytes <- B.hGetSome output 4096
      if B.null bytes then case P.finish decoder of
        Left err -> pure (Left err)
        Right events -> mapM_ emit events >> pure (Right ())
      else case P.feed decoder bytes of
        Left err -> pure (Left err)
        Right (next, events) -> mapM_ emit events >> go next
    update blocks = modifyMVar_ (updates status) $ \old -> do
      when (case old of Nothing -> True; Just _ -> False) $ writeChan (statusEvents status) Updated
      pure (Just blocks)
    emit (P.HeaderEvent header) = writeChan (statusEvents status) (Header header)
    emit (P.StatusEvent values) = either (ioError . userError) update (traverse R.parseBlock values)
    emit (P.TextEvent text) = either (ioError . userError) (update . (:[])) (R.parseBlock (object ["full_text" .= text]))
    emit _ = pure ()
