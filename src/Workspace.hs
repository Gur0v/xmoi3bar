module Workspace (scrollTarget, shown, scrollVisible, screenFor, desktopIndex) where

import Data.List (find, findIndex)

screenFor :: Eq a => a -> [(Int, a)] -> Maybe Int
screenFor rect = fmap fst . find ((== rect) . snd)

desktopIndex :: Eq a => a -> [a] -> Maybe Int
desktopIndex name = findIndex (== name)

shown :: Maybe Int -> Bool -> Bool
shown screen occupied = occupied || screen /= Nothing

scrollVisible :: Int -> Int -> [Int] -> Maybe Int
scrollVisible button current indices = do
  position <- lookup current (zip indices [0..])
  target <- scrollTarget button position (length indices)
  pure (indices !! target)

scrollTarget :: Int -> Int -> Int -> Maybe Int
scrollTarget button current count =
  let target = current + if button == 4 || button == 6 then -1 else 1
  in if button `elem` [4, 5, 6, 7] && current >= 0 && current < count && target >= 0 && target < count
       then Just target
       else Nothing
