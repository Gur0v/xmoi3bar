{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
module Render
  ( Block(..), Align(..), MinWidth(..), Workspace(..), WorkspaceState(..)
  , Cairo, Rect(..), Hit(..), Layout, parseBlock, layout, hitTest, draw
  ) where

import Control.Monad (forM, forM_, when)
import Data.Aeson hiding (withText)
import Data.Aeson.Types (parseEither)
import Data.List (find, mapAccumL)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.ByteString as B
import Foreign hiding (alignment)
import Foreign.C

data Align = AlignLeft | AlignCenter | AlignRight deriving (Eq, Show)
data MinWidth = Pixels Int | WidthText Text deriving (Eq, Show)
data Block = Block
  { fullText :: Text, shortText :: Maybe Text, blockName :: Maybe Text
  , blockInstance :: Maybe Text, foreground :: Maybe Text, background :: Maybe Text
  , border :: Maybe Text, borderTop :: Int, borderRight :: Int, borderBottom :: Int
  , borderLeft :: Int, minWidth :: MinWidth, alignment :: Align, urgent :: Bool
  , separator :: Bool, separatorWidth :: Int, markup :: Bool
  } deriving (Eq, Show)
data WorkspaceState = Focused | Active | Inactive | Urgent deriving (Eq, Show)
data Workspace = Workspace { workspaceName :: Text, workspaceState :: WorkspaceState } deriving (Eq, Show)
data Rect = Rect { rectX :: Int, rectY :: Int, rectWidth :: Int, rectHeight :: Int } deriving (Eq, Show)
data Hit = StatusHit Block Rect | WorkspaceHit Workspace Rect deriving (Eq, Show)
data Item = Status Block Text Rect Int Int | Button Workspace Rect deriving (Eq, Show)
data Layout = Layout Int Int Int [Item] deriving (Eq, Show)

parseBlock :: Value -> Either String Block
parseBlock = parseEither $ withObject "status block" $ \o -> do
  f <- o .: "full_text"
  s <- o .:? "short_text"
  n <- o .:? "name"
  i <- o .:? "instance"
  fg <- o .:? "color"
  bg <- o .:? "background"
  bd <- o .:? "border"
  bt <- max 0 <$> o .:? "border_top" .!= 1
  br <- max 0 <$> o .:? "border_right" .!= 1
  bb <- max 0 <$> o .:? "border_bottom" .!= 1
  bl <- max 0 <$> o .:? "border_left" .!= 1
  mw <- o .:? "min_width" .!= Number 0
  w <- case mw of
    String t -> pure (WidthText t)
    Number _ -> Pixels . max 0 <$> parseJSON mw
    _ -> fail "min_width must be an integer or string"
  a <- o .:? "align" .!= ("left" :: Text)
  al <- case a of
    "left" -> pure AlignLeft
    "center" -> pure AlignCenter
    "right" -> pure AlignRight
    _ -> fail "invalid alignment"
  u <- o .:? "urgent" .!= False
  sep <- o .:? "separator" .!= True
  sw <- max 0 <$> o .:? "separator_block_width" .!= 9
  m <- o .:? "markup" .!= ("none" :: Text)
  when (m /= "none" && m /= "pango") (fail "invalid markup")
  pure (Block f s n i fg bg bd bt br bb bl w al u sep sw (m == "pango"))

data Cairo
data PangoLayout
data FontDescription
foreign import ccall unsafe "pango_cairo_create_layout" createLayout :: Ptr Cairo -> IO (Ptr PangoLayout)
foreign import ccall unsafe "pango_cairo_show_layout" showLayout :: Ptr Cairo -> Ptr PangoLayout -> IO ()
foreign import ccall unsafe "pango_layout_set_text" setText :: Ptr PangoLayout -> CString -> CInt -> IO ()
foreign import ccall unsafe "pango_layout_set_markup" setMarkup :: Ptr PangoLayout -> CString -> CInt -> IO ()
foreign import ccall unsafe "pango_layout_get_pixel_size" getSize :: Ptr PangoLayout -> Ptr CInt -> Ptr CInt -> IO ()
foreign import ccall unsafe "pango_layout_set_font_description" setFont :: Ptr PangoLayout -> Ptr FontDescription -> IO ()
foreign import ccall unsafe "pango_font_description_from_string" fontFromString :: CString -> IO (Ptr FontDescription)
foreign import ccall unsafe "pango_font_description_free" freeFont :: Ptr FontDescription -> IO ()
foreign import ccall unsafe "g_object_unref" unref :: Ptr PangoLayout -> IO ()
foreign import ccall unsafe "cairo_set_source_rgba" source :: Ptr Cairo -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "cairo_rectangle" rectangle :: Ptr Cairo -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "cairo_fill" fill :: Ptr Cairo -> IO ()
foreign import ccall unsafe "cairo_move_to" moveTo :: Ptr Cairo -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "cairo_save" save :: Ptr Cairo -> IO ()
foreign import ccall unsafe "cairo_restore" restore :: Ptr Cairo -> IO ()
foreign import ccall unsafe "cairo_clip" clip :: Ptr Cairo -> IO ()

withText :: Text -> (CString -> IO a) -> IO a
withText t = B.useAsCString (T.encodeUtf8 t)

textLayout :: Ptr Cairo -> Text -> Bool -> Text -> IO (Ptr PangoLayout, Int, Int)
textLayout cr font marked text = do
  p <- createLayout cr
  withText font $ \s -> do
    f <- fontFromString s
    setFont p f
    freeFont f
  withText text $ \s -> if marked then setMarkup p s (-1) else setText p s (-1)
  (w,h) <- alloca $ \pw -> alloca $ \ph -> do
    getSize p pw ph
    (,) <$> (fromIntegral <$> peek pw) <*> (fromIntegral <$> peek ph)
  pure (p,w,h)

measure :: Ptr Cairo -> Text -> Bool -> Text -> IO Int
measure cr font marked t = do
  (p,w,_) <- textLayout cr font marked t
  unref p
  pure w

bounded :: Integer -> Int
bounded = fromInteger . max (toInteger (minBound :: Int)) . min (toInteger (maxBound :: Int))

layout :: Ptr Cairo -> Text -> Int -> Int -> [Workspace] -> [Block] -> IO Layout
layout cr font width height workspaces blocks = do
  let w = max 0 width; h = max 0 height
  wsWidths <- mapM (measure cr font False . workspaceName) workspaces
  let (_, buttons) = mapAccumL (\x (ws,tw) -> let r = Rect (bounded x) 0 (bounded (toInteger tw+10)) h in (x+toInteger tw+11, Button ws r)) 0 (zip workspaces wsWidths)
      left = case reverse buttons of Button _ r : _ -> toInteger (rectX r) + toInteger (rectWidth r); _ -> 0
      available = max 0 (toInteger w - left - (if left > 0 then 4 else 0) - 6)
  sizes <- forM blocks $ \b -> do
    f <- size b (fullText b)
    s <- traverse (size b) (shortText b)
    pure (f,s)
  let total flags = sum [if n == 0 then 0 else toInteger n + if j < length blocks - 1 then toInteger (max 0 (separatorWidth b)) else 0 | (j,(b,((n,_),_))) <- zip [0..] (zip blocks (zip (selected flags) sizes))]
      selected flags = zipWith (\flag (f,s) -> if flag then fromMaybe f s else f) flags sizes
      shorten flags idx b = if total flags < available || not (isJust (shortText b)) then flags else
        [old || j == idx || (isJust (blockName b) && blockName b == blockName other && isJust (shortText other)) | (j,(old,other)) <- zip [0..] (zip flags blocks)]
      flags = foldl (\fs (i,b) -> shorten fs i b) (replicate (length blocks) False) (zip [0..] blocks)
      chosen = selected flags
      start = toInteger w - 6 - total flags
      (_, statuses) = mapAccumL (\x (i,(b,(flag,(n,off)))) ->
        let t = if flag then fromMaybe (fullText b) (shortText b) else fullText b
            r = Rect (bounded x) 0 n h
            gap = if n > 0 && i < length blocks-1 then max 0 (separatorWidth b) else 0
        in (x+toInteger n+toInteger gap, Status b t r off gap)) start (zip [0..] (zip blocks (zip flags chosen)))
  pure (Layout w h (bounded (min (toInteger w) (left + if left > 0 then 4 else 0))) (buttons ++ statuses))
  where
    size b t | T.null t = pure (0,0)
    size b t = do
      tw <- measure cr font (markup b) t
      mw <- case minWidth b of Pixels n -> pure (max 0 n); WidthText x -> measure cr font False x
      let borders = if isJust (border b) then toInteger (max 0 (borderLeft b)) + toInteger (max 0 (borderRight b)) else 0
          n = bounded (max (toInteger mw) (toInteger tw+borders))
          extra = bounded (max 0 (toInteger n - toInteger tw - borders))
          off = case alignment b of AlignLeft -> 0; AlignCenter -> extra `div` 2; AlignRight -> extra
      pure (n,off)

hitTest :: Layout -> Int -> Int -> Maybe Hit
hitTest (Layout w h left items) x y
  | x < 0 || x >= w || y < 0 || y >= h = Nothing
  | otherwise = toHit <$> find contains (reverse items)
  where
    rect (Button _ r) = r
    rect (Status _ _ r _ _) = r
    contains item = let r = rect item in (case item of Status {} -> x >= left; _ -> True) && x >= rectX r && toInteger x < toInteger (rectX r) + toInteger (rectWidth r)
    toHit (Button ws r) = WorkspaceHit ws r
    toHit (Status b _ r _ _) = StatusHit b r

draw :: Ptr Cairo -> Text -> Layout -> IO ()
draw cr font (Layout w h left items) = do
  save cr
  box "#000000" (Rect 0 0 w h)
  forM_ items $ \item -> case item of
    Button ws r -> do
      let fg = case workspaceState ws of
            Focused -> "#ffffff"
            Active -> "#ffffff"
            Inactive -> "#c0c0c0"
            Urgent -> "#ff0000"
      label fg False (workspaceName ws) (bounded (toInteger (rectX r)+5)) r
    Status b t r off gap -> when (rectWidth r > 0) $ do
      save cr
      rectangle cr (fromIntegral left) 0 (fromIntegral (w - left)) (fromIntegral h)
      clip cr
      let fg = if urgent b then "#ffffff" else fromMaybe "#ffffff" (foreground b)
          bg = if urgent b then "#900000" else fromMaybe "#000000" (background b)
          bd = if urgent b then "#2f343a" else fromMaybe "#000000" (border b)
          has = isJust (border b)
      when (has || isJust (background b) || urgent b) $ do
        box bd (inset 0 1 0 1 r)
        box bg (inset (if has then borderLeft b else 0) (bounded (1 + if has then toInteger (max 0 (borderTop b)) else 0)) (if has then borderRight b else 0) (bounded (1 + if has then toInteger (max 0 (borderBottom b)) else 0)) r)
      label fg (markup b) t (bounded (toInteger (rectX r) + toInteger off + if has then toInteger (max 0 (borderLeft b)) else 0)) r
      when (separator b && gap > 0) $ box "#666666" (Rect (bounded (toInteger (rectX r) + toInteger (rectWidth r) + toInteger gap `div` 2)) 4 1 (max 0 (h-8)))
      restore cr
  restore cr
  where
    inset l t r b a = Rect (bounded (toInteger (rectX a)+toInteger l)) (bounded (toInteger (rectY a)+toInteger t)) (bounded (max 0 (toInteger (rectWidth a)-toInteger l-toInteger r))) (bounded (max 0 (toInteger (rectHeight a)-toInteger t-toInteger b)))
    box col r = when (rectWidth r > 0 && rectHeight r > 0) $ do
      color col
      rectangle cr (fromIntegral (rectX r)) (fromIntegral (rectY r)) (fromIntegral (rectWidth r)) (fromIntegral (rectHeight r))
      fill cr
    color c = let s = T.unpack c; digit x = if x >= '0' && x <= '9' then fromEnum x - fromEnum '0' else if x >= 'a' && x <= 'f' then fromEnum x - fromEnum 'a' + 10 else if x >= 'A' && x <= 'F' then fromEnum x - fromEnum 'A' + 10 else 0
                  pair a b = fromIntegral (digit a*16+digit b) / 255
              in case s of
                ['#',a,b,c',d,e,f] -> source cr (pair a b) (pair c' d) (pair e f) 1
                ['#',a,b,c',d,e,f,g,i] -> source cr (pair a b) (pair c' d) (pair e f) (pair g i)
                _ -> source cr 1 1 1 1
    label col marked t x r = do
      (p,_,th) <- textLayout cr font marked t
      save cr
      rectangle cr (fromIntegral (rectX r)) 0 (fromIntegral (rectWidth r)) (fromIntegral h)
      clip cr
      color col
      moveTo cr (fromIntegral x) (fromIntegral ((h-th) `div` 2))
      showLayout cr p
      restore cr
      unref p
