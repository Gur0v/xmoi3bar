{-# LANGUAGE OverloadedStrings #-}
module Protocol
  ( Header(..), Event(..), Decoder, statusDecoder, clickDecoder, feed, finish
  , encodeHeader, encodeStatus, encodeClick
  ) where

import Data.Aeson
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import Data.Text (Text)
import qualified Data.Text.Encoding as T
import Data.Word (Word8)

data Header = Header
  { version :: Int
  , stopSignal :: Maybe Int
  , contSignal :: Maybe Int
  , clickEvents :: Maybe Bool
  } deriving (Eq, Show)

instance FromJSON Header where
  parseJSON = withObject "header" $ \o -> Header <$> o .: "version"
    <*> o .:? "stop_signal" <*> o .:? "cont_signal" <*> o .:? "click_events"

instance ToJSON Header where
  toJSON h = object $ ["version" .= version h]
    ++ maybe [] (\x -> ["stop_signal" .= x]) (stopSignal h)
    ++ maybe [] (\x -> ["cont_signal" .= x]) (contSignal h)
    ++ maybe [] (\x -> ["click_events" .= x]) (clickEvents h)

data Event = HeaderEvent Header | TextEvent Text | StatusEvent [Value] | ClickEvent Value
  deriving (Eq, Show)

data Mode = Initial | Plain | OpenStatus | StatusFirst | StatusNext | StatusValue | OpenClick | ClickFirst | ClickNext | ClickValue | Closed
  deriving (Eq, Show)
data Decoder = Decoder Mode B.ByteString | Lines Mode [B.ByteString] Int | Framing Mode [B.ByteString] Int Int Bool Bool deriving (Eq, Show)

inputLimit :: Int
inputLimit = 1024 * 1024

statusDecoder, clickDecoder :: Decoder
statusDecoder = Decoder Initial B.empty
clickDecoder = Decoder OpenClick B.empty

feed :: Decoder -> B.ByteString -> Either String (Decoder, [Event])
feed (Framing mode parts size depth quoted escaped) chunk = scanFrame mode parts size depth quoted escaped chunk []
feed (Lines mode parts size) chunk = case B.elemIndex 10 chunk of
  Nothing
    | B.length chunk > inputLimit - size -> Left "line too long"
    | B.null chunk -> Right (Lines mode parts size, [])
    | otherwise -> Right (Lines mode (chunk : parts) (size + B.length chunk), [])
  Just n
    | n > inputLimit - size -> Left "line too long"
    | otherwise -> feed (Decoder mode B.empty) (B.concat (reverse (B.take n chunk : parts)) <> B.drop n chunk)
feed (Decoder mode pending) chunk = go mode (pending <> chunk) []
  where
    done m b events = Right (Decoder m b, reverse events)
    go Initial b events = case B.elemIndex 10 b of
      Nothing | B.length b > inputLimit -> Left "line too long"
              | otherwise -> Right (Lines Initial [b | not (B.null b)] (B.length b), reverse events)
      Just n | n > inputLimit -> Left "line too long"
      Just n -> let (line, rest) = B.splitAt n b in
        case eitherDecodeStrict' line :: Either String Value of
          Right (Object o) | Just _ <- parseVersion o -> do
            h <- parseEither parseJSON (Object o)
            if version h /= 1 then Left "unsupported protocol version"
              else go OpenStatus (B.drop 1 rest) (HeaderEvent h : events)
          _ -> plainLine line >>= \e -> go Plain (B.drop 1 rest) (e : events)
    go Plain b events = case B.elemIndex 10 b of
      Nothing | B.length b > inputLimit -> Left "line too long"
              | otherwise -> Right (Lines Plain [b | not (B.null b)] (B.length b), reverse events)
      Just n | n > inputLimit -> Left "line too long"
      Just n -> let (line, rest) = B.splitAt n b in
        plainLine line >>= \e -> go Plain (B.drop 1 rest) (e : events)
    go mode' b events
      | mode' == Closed = if B.all space b then done Closed B.empty events else Left "data after stream end"
      | otherwise = let s = B.dropWhile space b in
          if B.null s then done mode' B.empty events else
          case mode' of
            OpenStatus -> opening StatusFirst s events
            OpenClick -> opening ClickFirst s events
            StatusFirst -> element StatusValue 91 s events
            ClickFirst -> element ClickValue 123 s events
            StatusNext -> separator StatusValue s events
            ClickNext -> separator ClickValue s events
            StatusValue -> value StatusNext 91 s events
            ClickValue -> value ClickNext 123 s events
            _ -> Left "invalid decoder state"
    opening next s events = if B.head s == 91 then go next (B.tail s) events else Left "expected stream array"
    element next start s events
      | B.head s == 93 = go Closed (B.tail s) events
      | otherwise = value (if next == StatusValue then StatusNext else ClickNext) start s events
    separator next s events = case B.head s of
      93 -> go Closed (B.tail s) events
      44 -> go next (B.tail s) events
      _ -> Left "expected comma or end of stream"
    value next start s events
      | B.head s /= start = Left "unexpected stream element"
      | otherwise = do
          (d, more) <- scanFrame next [] 0 0 False False s []
          Right (d, reverse events ++ more)
    plainLine = either (Left . show) (Right . TextEvent) . T.decodeUtf8'
    parseVersion o = parseEither (\x -> x .: "version" :: Parser Int) o `eitherMaybe` ()
    eitherMaybe (Right x) _ = Just x
    eitherMaybe _ _ = Nothing

space :: Word8 -> Bool
space w = w == 32 || w == 9 || w == 10 || w == 13

scanFrame :: Mode -> [B.ByteString] -> Int -> Int -> Bool -> Bool -> B.ByteString -> [Event] -> Either String (Decoder, [Event])
scanFrame mode parts size depth quoted escaped chunk events = scan 0 depth quoted escaped
  where
    scan n d q e
      | n == B.length chunk = Right (Framing mode (if B.null chunk then parts else chunk : parts) (size + n) d q e, events)
      | n >= inputLimit - size = Left "frame too long"
      | otherwise = let c = B.index chunk n in
          if q then scan (n+1) d (e || c /= 34) (not e && c == 92)
          else if c == 34 then scan (n+1) d True False
          else if c == 91 || c == 123 then scan (n+1) (d+1) False False
          else if c == 93 || c == 125 then
            if d == 1 then do
              v <- eitherDecodeStrict' (B.concat (reverse (B.take (n+1) chunk : parts)))
              event <- if mode == StatusNext then statusEvent v else clickEvent v
              (decoder, more) <- feed (Decoder mode B.empty) (B.drop (n+1) chunk)
              Right (decoder, events ++ event : more)
            else scan (n+1) (d-1) False False
          else scan (n+1) d False False

statusEvent :: Value -> Either String Event
statusEvent (Array xs) = StatusEvent <$> traverse block (foldr (:) [] xs)
  where
    block v@(Object _) = do
      _ <- parseEither (withObject "block" (\o -> o .: "full_text" :: Parser Text)) v
      pure v
    block _ = Left "expected block object"
statusEvent _ = Left "expected status array"

clickEvent :: Value -> Either String Event
clickEvent v@(Object _) = Right (ClickEvent v)
clickEvent _ = Left "expected click object"

finish :: Decoder -> Either String [Event]
finish (Framing _ _ _ _ _ _) = Left "incomplete protocol stream"
finish (Lines mode parts _) = finish (Decoder mode (B.concat (reverse parts)))
finish (Decoder mode b) = case mode of
  Initial | B.null b -> Right []
  Initial -> (:[]) . TextEvent <$> either (Left . show) Right (T.decodeUtf8' b)
  Plain | B.null b -> Right []
  Plain -> (:[]) . TextEvent <$> either (Left . show) Right (T.decodeUtf8' b)
  Closed -> Right []
  StatusNext | B.all space b -> Right []
  ClickNext | B.all space b -> Right []
  StatusFirst | B.all space b -> Right []
  ClickFirst | B.all space b -> Right []
  _ -> Left "incomplete protocol stream"

encodeHeader :: Header -> B.ByteString
encodeHeader h = L.toStrict (encode h) <> "\n"

encodeStatus :: [Value] -> B.ByteString
encodeStatus = L.toStrict . encode

encodeClick :: Value -> B.ByteString
encodeClick = L.toStrict . encode
