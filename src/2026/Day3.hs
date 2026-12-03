module Day3 where

import Data.List (nub)
import Data.Maybe (catMaybes)
import Data.Monoid (Sum (..))
import qualified Data.Set as S

type Coord = (Int, Int)

type MaxTreeCoord = Int

part1 :: IO (Sum Int)
part1 = do
  allTrees <- getInput
  let allTreesSet = S.fromList allTrees
  -- there is surely some l33t way for me to avoid the lambda here...
  let (maxTreeX, maxTreeY) = foldl' (\(x1, y1) -> \(x2, y2) -> (max x1 x2, max y1 y2)) (0, 0) allTrees
  let maxTreeCoord = min maxTreeX maxTreeY
  return (foldMap (Sum . countSquares maxTreeCoord allTreesSet) allTrees)

part2 :: IO Int
part2 = do
  allTrees <- getInput
  let allTreesSet = S.fromList allTrees
  -- there is surely some l33t way for me to avoid the lambda here...
  let (maxTreeX, maxTreeY) = foldl' (\(x1, y1) -> \(x2, y2) -> (max x1 x2, max y1 y2)) (0, 0) allTrees
  return . length . nub . concatMap (getSquaresFormed (maxTreeX, maxTreeY) allTreesSet) $ allTrees

-- in this function I could filter `otherTrees` to only include those trees that actually are to the right of or below the current tree...
countSquares :: MaxTreeCoord -> S.Set Coord -> Coord -> Int
countSquares m otherTrees (x, y) = length . filter (doesFormSquare (x, y) otherTrees) $ [1 .. maxStep]
  where
    maxStep = min (m - x) (m - y)

doesFormSquare :: Coord -> S.Set Coord -> Int -> Bool
doesFormSquare (x, y) otherTrees n = (== 3) . S.size . (S.intersection cornerCandidates) $ otherTrees
  where
    cornerCandidates = S.fromList [(x, y + n), (x + n, y), (x + n, y + n)]

getSquaresFormed :: (MaxTreeCoord, MaxTreeCoord) -> S.Set Coord -> Coord -> [S.Set Coord]
getSquaresFormed (maxX, maxY) otherTrees (x, y) = catMaybes [(getSquareIfExists (x, y) otherTrees a b) | a <- [0 .. maxX], b <- [0 .. maxY]]

getSquareIfExists :: Coord -> S.Set Coord -> Int -> Int -> Maybe (S.Set Coord)
getSquareIfExists (x, y) otherTrees a b =
  if ((== 3) . S.size . (S.intersection cornerCandidates) $ otherTrees) then Just (S.insert (x, y) cornerCandidates) else Nothing
  where
    cornerCandidates = S.fromList [(x + a, y + b), (x + a + b, y + b - a), (x + b, y - a)]

getInput :: IO [Coord]
getInput = getTreePositions . lines <$> readFile "./fixtures/input3.txt"
  where
    getTreePositions :: [[Char]] -> [Coord]
    getTreePositions input = [(x, y) | (y, xs) <- zip [0 ..] input, (x, c) <- zip [0 ..] xs, c == '#']
