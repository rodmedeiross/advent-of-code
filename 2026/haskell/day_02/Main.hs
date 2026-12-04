module Day02 where

import Data.List (elemIndex, sortBy, sortOn)
import Data.Maybe (fromJust)
import Data.Ord (Down (..), comparing)

path :: String
path = "roygbv"

getIndex :: Char -> Int
getIndex = fromJust . (`elemIndex` path)

main :: IO ()
main = do
  content <- readFile "input.txt"
  -- let content = "roygbv"
  let cleanContent = filter (/= '\n') content
  let sorted = sortOn (\x -> (x /= 'r', Down (getIndex x))) cleanContent
  let res = foldl (\t y -> (fst t + (getIndex y - getIndex (snd t) - 1) `mod` 6 + 1, y)) (0, 'r') sorted
  -- print cleanContent
  -- print sorted
  print res
