{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
import Render
import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Data.Word (Word32)
import Foreign hiding (alignment)
import Foreign.C

data Surface
foreign import ccall unsafe "cairo_image_surface_create" surfaceCreate :: CInt -> CInt -> CInt -> IO (Ptr Surface)
foreign import ccall unsafe "cairo_surface_destroy" surfaceDestroy :: Ptr Surface -> IO ()
foreign import ccall unsafe "cairo_create" cairoCreate :: Ptr Surface -> IO (Ptr Cairo)
foreign import ccall unsafe "cairo_destroy" cairoDestroy :: Ptr Cairo -> IO ()
foreign import ccall unsafe "cairo_surface_flush" surfaceFlush :: Ptr Surface -> IO ()
foreign import ccall unsafe "cairo_image_surface_get_data" surfaceData :: Ptr Surface -> IO (Ptr Word32)
foreign import ccall unsafe "cairo_image_surface_get_stride" surfaceStride :: Ptr Surface -> IO CInt

check :: String -> Bool -> IO ()
check label ok = unless ok (error label)

main :: IO ()
main = do
  s <- surfaceCreate 0 120 24
  cr <- cairoCreate s
  let ws = Workspace "1" Focused
      block = either error id $ parseBlock $ object ["full_text" .= ("status" :: String), "min_width" .= (200 :: Int), "background" .= ("#ff0000" :: String)]
  l <- layout cr "Sans 10" 120 24 [ws] [block]
  let Just (WorkspaceHit _ wr) = hitTest l 1 1
      edge = rectX wr + rectWidth wr
  check "workspace hit protected" (hitTest l 1 1 == Just (WorkspaceHit ws wr))
  check "workspace gap protected" (hitTest l edge 1 == Nothing)
  check "status hit after gap" (case hitTest l (edge + 4) 1 of Just (StatusHit _ _) -> True; _ -> False)
  check "outside hit" (hitTest l 120 1 == Nothing && hitTest l 1 24 == Nothing)
  draw cr "Sans 10" l
  surfaceFlush s
  pixels <- surfaceData s
  stride <- fromIntegral <$> surfaceStride s
  workspacePixel <- peekByteOff pixels (stride + 4) :: IO Word32
  gapPixel <- peekByteOff pixels (stride + edge * 4) :: IO Word32
  statusPixel <- peekByteOff pixels (stride + (edge + 4) * 4) :: IO Word32
  check "workspace not painted by status" (workspacePixel == 0xff000000)
  check "gap not painted by status" (gapPixel == 0xff000000)
  check "status visible" (statusPixel == 0xffff0000)
  narrow <- layout cr "Sans 10" 5 24 [ws] [block]
  check "workspace wider than bar" (case hitTest narrow 1 1 of Just (WorkspaceHit _ _) -> True; _ -> False)
  draw cr "Sans 10" narrow
  let huge = block { minWidth = Pixels maxBound, border = Just "#ffffff", borderLeft = maxBound, borderRight = maxBound, borderTop = maxBound, borderBottom = maxBound, separatorWidth = maxBound, alignment = AlignRight }
  extreme <- layout cr "Sans 10" 120 24 [] [huge, huge, block]
  check "extreme widths preserve rightmost status" (case hitTest extreme 113 1 of Just (StatusHit b _) -> b == block; _ -> False)
  draw cr "Sans 10" extreme
  bordered <- layout cr "Sans 10" 120 24 [] [huge]
  check "extreme borders remain visible" (case hitTest bordered 1 1 of Just (StatusHit _ r) -> rectWidth r == maxBound; _ -> False)
  draw cr "Sans 10" bordered
  cairoDestroy cr
  surfaceDestroy s
