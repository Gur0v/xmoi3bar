{-# LANGUAGE OverloadedStrings #-}
import Protocol
import Workspace (desktopIndex, screenFor, scrollTarget, scrollVisible, shown)
import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.Text.Encoding as T
import Control.Monad (foldM, unless)

check :: String -> Bool -> IO ()
check label ok = unless ok (error label)

chunks :: Decoder -> B.ByteString -> Either String (Decoder, [Event])
chunks d input = foldM step (d, []) (map B.singleton (B.unpack input))
  where step (state, events) byte = do
          (state', more) <- feed state byte
          pure (state', events ++ more)

main :: IO ()
main = do
  check "desktop order" (desktopIndex "one" ["two", "one"] == Just 1 && desktopIndex "missing" ["one"] == Nothing && desktopIndex "3" ["1", "", "3", ""] == Just 2)
  check "screen geometry" (screenFor (0, 0, 1920, 1080) [(7, (1920, 0, 1920, 1080)), (3, (0, 0, 1920, 1080))] == Just 3)
  check "workspace visibility" (not (shown Nothing False) && shown Nothing True && shown (Just 0) False && shown (Just 1) False)
  check "scroll visible workspaces" (scrollVisible 5 0 [0,2,9] == Just 2 && scrollVisible 4 9 [0,2,9] == Just 2 && scrollVisible 5 9 [0,2,9] == Nothing)
  check "scroll previous" (scrollTarget 4 1 3 == Just 0 && scrollTarget 6 1 3 == Just 0)
  check "scroll next" (scrollTarget 5 1 3 == Just 2 && scrollTarget 7 1 3 == Just 2)
  check "scroll boundaries" (scrollTarget 4 0 3 == Nothing && scrollTarget 5 2 3 == Nothing && scrollTarget 1 1 3 == Nothing)
  let input = T.encodeUtf8 "{\"version\":1,\"click_events\":true}\n[\n[{\"full_text\":\"a\\\" ] é\",\"min_width\":10,\"_extra\":true}],\n[]"
  case chunks statusDecoder input of
    Right (d, [HeaderEvent h, StatusEvent [Object _], StatusEvent []]) -> do
      check "header" (version h == 1 && clickEvents h == Just True)
      check "open stream finish" (finish d == Right [])
    other -> error (show other)
  case chunks statusDecoder "hello\nworld" of
    Right (d, [TextEvent "hello"]) -> check "plain remainder" (finish d == Right [TextEvent "world"])
    other -> error (show other)
  case chunks clickDecoder "[\n{\"button\":1,\"name\":\"x\"}, {\"button\":2}]" of
    Right (d, [ClickEvent _, ClickEvent _]) -> check "closed click stream" (finish d == Right [])
    other -> error (show other)
  check "bad block" (case feed statusDecoder "{\"version\":1}\n[[{}]]" of Left _ -> True; _ -> False)
  check "trailing comma" (case feed clickDecoder "[{},]" of Left _ -> True; _ -> False)
  check "incomplete" (case feed clickDecoder "[{" of Right (d, _) -> either (const True) (const False) (finish d); _ -> False)
  check "header encoding" (eitherDecodeStrict' (encodeHeader (Header 1 Nothing Nothing (Just True))) == Right (Header 1 Nothing Nothing (Just True)))
  let stream = "[{\"nested\":[{\"s\":\"\\\\\\\"}\"}]},{\"button\":2}]"
  let expected = feed clickDecoder stream
  mapM_ (\n -> check "chunk boundary" ((do
    (d, a) <- feed clickDecoder (B.take n stream)
    (d', b) <- feed d (B.drop n stream)
    pure (d', a ++ b)) == expected)) [0 .. B.length stream]
  check "invalid frame" (case chunks clickDecoder "[{]" of Left _ -> True; _ -> False)
  check "post-close data" (case feed clickDecoder "[]x" of Left _ -> True; _ -> False)
  check "partial frame at eof" (case chunks clickDecoder "[{\"x\":\"abc" of Right (d, _) -> either (const True) (const False) (finish d); _ -> False)
  let limit = 1024 * 1024
      large = B.replicate limit 97
      fails = either (const True) (const False)
  check "line limit at eof" (case feed statusDecoder large of Right (d, _) -> not (fails (finish d)); _ -> False)
  check "line limit exceeded" (fails (feed statusDecoder (large <> "a\n")))
  check "fragmented line limit" (case feed statusDecoder large of Right (d, _) -> fails (feed d "a"); _ -> False)
  check "plain line limit" (case feed statusDecoder "plain\n" of Right (d, _) -> fails (feed d (large <> "a")); _ -> False)
  let frame = "{\"x\":\"" <> B.replicate (limit - 8) 97 <> "\"}"
  check "frame limit" (not (fails (feed clickDecoder ("[" <> frame))))
  check "frame limit exceeded" (fails (feed clickDecoder ("[" <> B.init frame <> "a}")))
  check "fragmented frame limit" (case feed clickDecoder ("[" <> B.init frame) of Right (d, _) -> fails (feed d "a}"); _ -> False)
