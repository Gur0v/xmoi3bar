{-# LANGUAGE OverloadedStrings #-}
module XMonad.Xmoi3bar (xmoi3barLogHook) where

import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as L
import Graphics.X11.Xlib.Extras (changeProperty8, propModeReplace)
import XMonad
import XMonad.Hooks.UrgencyHook (readUrgents)
import XMonad.Util.WorkspaceCompare (getSortByIndex)
import qualified XMonad.StackSet as W

xmoi3barLogHook :: X ()
xmoi3barLogHook = do
  ws <- gets windowset
  urgent <- readUrgents
  sortWorkspaces <- getSortByIndex
  property <- getAtom "_XMOI3BAR_STATE"
  utf8 <- getAtom "UTF8_STRING"
  root <- asks theRoot
  let screens = W.current ws : W.visible ws
      workspace w = object
        [ "name" .= W.tag w
        , "screen" .= fmap (fromEnum . W.screen) (lookupScreen w screens)
        , "focused" .= (W.tag w == W.currentTag ws)
        , "occupied" .= maybe False (const True) (W.stack w)
        , "urgent" .= any (`elem` urgent) (W.integrate' (W.stack w))
        ]
      lookupScreen w = foldr (\s found -> if W.tag (W.workspace s) == W.tag w then Just s else found) Nothing
      screen s = let Rectangle x y w h = screenRect (W.screenDetail s)
                 in object ["id" .= fromEnum (W.screen s), "x" .= x, "y" .= y, "width" .= w, "height" .= h]
      state = object ["version" .= (1 :: Int), "screens" .= map screen screens, "workspaces" .= map workspace (sortWorkspaces (W.workspaces ws))]
  withDisplay $ \d -> io $ changeProperty8 d root property utf8 propModeReplace (map fromIntegral (L.unpack (encode state)))
