module Main where

import Control.Concurrent
import Control.Monad
import qualified Data.ByteString as B
import qualified Status as S
import System.Timeout

within :: String -> IO a -> IO a
within label action = do
  result <- timeout 5000000 action
  maybe (fail (label ++ " timed out")) pure result

main :: IO ()
main = do
  within "EOF" $ S.withStatus "printf 'one\ntwo\n'" $ \status -> do
    first <- readChan (S.statusEvents status)
    case first of
      S.Updated -> pure ()
      _ -> fail "expected update"
    next <- readChan (S.statusEvents status)
    case next of
      S.Stopped -> pure ()
      S.Updated -> readChan (S.statusEvents status) >>= \event -> case event of
        S.Stopped -> pure ()
        _ -> fail "expected stopped after EOF"
      _ -> fail "expected stopped after EOF"
    blocks <- S.takeUpdate status
    when (maybe True null blocks) (fail "missing retained text update")
    accepted <- S.sendClick status mempty
    when accepted (fail "click accepted after EOF")
  within "malformed stream" $ S.withStatus "printf '{\"version\":1}\n[\n!'; sleep 30" $ \status -> do
    let awaitFailure = do
          event <- readChan (S.statusEvents status)
          case event of
            S.Failed _ -> pure ()
            S.Stopped -> fail "malformed stream reported as clean EOF"
            _ -> awaitFailure
    awaitFailure
    extra <- timeout 100000 (readChan (S.statusEvents status))
    case extra of
      Nothing -> pure ()
      Just _ -> fail "unexpected event after failure"
  within "click queue" $ S.withStatus "sleep 1; cat >/dev/null; sleep 10" $ \status -> do
    void $ S.sendClick status (B.replicate 16384 120)
    let fill = do
          accepted <- S.sendClick status (B.replicate 16384 120)
          when accepted fill
    fill
    let retry = do
          threadDelay 10000
          accepted <- S.sendClick status mempty
          unless accepted retry
    retry
