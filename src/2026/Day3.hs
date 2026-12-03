module Day3 where

import Data.Bifunctor (bimap)
import Data.Monoid (Sum (..))
import Data.Semigroup (Max (..))
import qualified Data.Set as S

type Coord = (Int, Int)

type MaxTreeCoord = Int

part1 :: IO (Sum Int)
part1 = do
  allTrees <- getInput
  let allTreesSet = S.fromList allTrees
  let (Max maxTreeX, Max maxTreeY) = foldMap (bimap Max Max) allTrees
  let maxTreeCoord = min maxTreeX maxTreeY
  return . foldMap (Sum . countSquares maxTreeCoord allTreesSet) $ allTrees

part2 :: IO (Sum Int)
part2 = do
  allTrees <- getInput
  let allTreesSet = S.fromList allTrees
  let (Max maxTreeX, Max maxTreeY) = foldMap (bimap Max Max) allTrees
  return . foldMap (Sum . countSquares' (maxTreeX, maxTreeY) allTreesSet) $ allTrees

-- in this function I could filter `otherTrees` to only include those trees that actually are to the right of or below the current tree...
countSquares :: MaxTreeCoord -> S.Set Coord -> Coord -> Int
countSquares m otherTrees (x, y) = length . filter (doesFormSquare (x, y) otherTrees) $ [1 .. maxStep]
  where
    maxStep = min (m - x) (m - y)

doesFormSquare :: Coord -> S.Set Coord -> Int -> Bool
doesFormSquare (x, y) otherTrees n = (== 3) . S.size . S.intersection cornerCandidates $ otherTrees
  where
    cornerCandidates = S.fromList [(x, y + n), (x + n, y), (x + n, y + n)]

countSquares' :: (MaxTreeCoord, MaxTreeCoord) -> S.Set Coord -> Coord -> Int
countSquares' (maxX, maxY) otherTrees (x, y) =
  length
    [ ()
    | a <- [1 .. min (maxX - x) y],
      b <- [0 .. min (maxX - x - a) (maxY - y)],
      doesFormSquare' (x, y) otherTrees a b
    ]

doesFormSquare' :: Coord -> S.Set Coord -> Int -> Int -> Bool
doesFormSquare' (x, y) otherTrees a b = (== 3) . S.size . S.intersection cornerCandidates $ otherTrees
  where
    cornerCandidates = S.fromList [(x + a, y + b), (x + a + b, y + b - a), (x + b, y - a)]

getInput :: IO [Coord]
getInput = getTreePositions . lines <$> readFile "./fixtures/input3.txt"
  where
    getTreePositions :: [[Char]] -> [Coord]
    getTreePositions input = [(x, y) | (y, xs) <- zip [0 ..] input, (x, c) <- zip [0 ..] xs, c == '#']
