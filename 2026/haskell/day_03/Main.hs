module Day03 where

import Data.Array qualified as A
import Data.List (find, nub, sort)
import Data.Set qualified as S
import Test.QuickCheck

type Row = Int

type Col = Int

type Coord = (Row, Col)

type Tale = (Char, Coord)

type Terrain = [Tale]

data Direction = Right' | Down' | Diagonal' deriving (Show, Eq, Enum)

type Vector = (Int, Int)

testInput :: String
testInput = "#.#.#\n.....\n#.#.#\n.....\n#.#.#"

testInput2 :: String
testInput2 = "#####\n#####\n#####\n#####\n#####"

testInput3 :: String
testInput3 = "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#"

testInput4 :: String
testInput4 = "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#."

tree :: Char
tree = '#'

fromList' :: [String] -> Terrain
fromList' xs = concatMap (\(r, rs) -> zipWith (\c char -> (char, (r, c))) [0 ..] rs) $ zip [0 ..] xs

lookAt' :: S.Set Tale -> Coord -> Bool
lookAt' s c = S.member (tree, c) s

-- move :: Coord -> Direction -> Coord
-- move (l, c) Right' = (l, c + 1)
-- move (l, c) Down' = (l + 1, c)
-- move (l, c) Diagonal' = (l + 1, c + 1)

move3D :: Int -> Coord -> [Coord]
move3D n (l, c) = [(l, c + n), (l + n, c), (l + n, c + n)]

lastCoord :: Terrain -> Coord
lastCoord = snd . last

whithinBounds :: Coord -> Coord -> Bool
whithinBounds (il, ic) (ol, oc) = il <= ol && ic <= oc && il >= 0 && ic >= 0 && ol >= 0 && oc >= 0

getVector :: Coord -> Coord -> Vector
getVector (xi, yi) (xii, yii) = (xii - xi, yii - yi)

rotateVector :: Vector -> Vector
rotateVector (x, y) = (y, -x)

addVector :: Vector -> Vector -> Vector
addVector (xa, ya) (xb, yb) = (xa + xb, ya + yb)

findCoord :: Coord -> Vector -> Coord
findCoord (l, c) (x, y) = (l + x, c + y)

prop_rotation :: Vector -> Bool
prop_rotation v = (rotateVector . rotateVector . rotateVector . rotateVector) v == v

findSquare :: S.Set Tale -> Terrain -> [[Coord]]
findSquare _ [] = []
findSquare setTree ((_, c) : tt) =
  nub $
    ( filter
        (all (lookAt' setTree))
        ( map
            ( \(_, ci) ->
                let fstt = getVector c ci
                    scdd = rotateVector fstt
                    trdd = findCoord c scdd
                    last = findCoord trdd fstt
                 in sort [c, ci, trdd, last]
            )
            tt
        )
    )
      ++ findSquare setTree tt

-- lookup' :: S.Set Tale -> Coord -> Coord -> Direction -> [Coord]
-- lookup' t coord (ll, lc) d = filter (lookAt' t) $ takeWhile (\(l, c) -> l <= ll && c <= lc) $ drop 1 $ iterate (`move` d) coord

-- countSquare :: Coord -> [[Coord]] -> Int
-- countSquare c t = takeWhile () $ iterate (`move3D` c) [1..]

main :: IO ()
main = do
  quickCheck prop_rotation
  content <- fromList' . lines <$> readFile "input.txt"
  -- let content = fromList' . lines $ testInput4
  let trees = filter (\(t, _) -> t == tree) content
  let treesSet = S.fromList trees
  let lastC = lastCoord content
  -- let res = foldr (\(_, c) ss -> let group = map (lookup' treesSet c lastC) [Right' ..] in if not $ any null group then group : ss else ss) [] trees
  -- let res = foldr (\(_, c) ss -> length (filter (all (lookAt' treesSet)) $ takeWhile (all (`whithinBounds` lastC)) $ map (`move3D` c) [1 ..]) + ss) 0 trees
  let res = findSquare treesSet trees
  print trees
  print lastC
  print res
  print $ length res
