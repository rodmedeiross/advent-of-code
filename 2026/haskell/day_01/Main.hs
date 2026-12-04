import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))

testInput :: String
testInput =
  unlines
    [ "57",
      "57",
      "55",
      "57",
      "76",
      "78",
      "57",
      "45",
      "43",
      "78",
      "43",
      "76",
      "43",
      "78",
      "57",
      "45",
      "57",
      "76",
      "43",
      "43",
      "76"
    ]

listNum :: String -> [Int]
listNum = map read . lines

main :: IO ()
main = do
  content <- readFile "input.txt"
  -- let content = testInput
  let res = product 
    $ take 3 [fst x | x <- sortOn (Down . snd) 
    $ Map.toList $ Map.fromListWith (+) [(x, 1) | x <- listNum content]]
  let res2 = product $ take 3 [fst x | x <- sortOn snd $ Map.toList $ Map.fromListWith (+) [(x, 1) | x <- listNum content]]
  print res
  print res2
