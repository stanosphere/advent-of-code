module Day4 where

import Data.Foldable (find)
import Data.List.Extra (chunksOf, minimumOn)
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))

part1 :: IO (Sum Int)
part1 = foldMap (Sum . getShortestSeq) <$> getInput

part2 :: IO Int
part2 = getShortestSeq . unlines <$> getInput

getInput :: IO [String]
getInput = lines <$> readFile "./fixtures/input4.txt"

getShortestSeq :: [Char] -> Int
getShortestSeq xs = fromMaybe len . find (allChunksMatch . (`chunksOf` xs)) $ [1 .. len]
  where
    len = length xs

getMostConstrainedChunk :: Int -> [[Char]] -> [Char]
getMostConstrainedChunk n = minimumOn (length . filter (== '?')) . filter ((== n) . length)

-- is there any candidate repeat unit which matches all chunks?
allChunksMatch :: [[Char]] -> Bool
allChunksMatch xs = any (\c -> all (chunksMatch c) xs) candidateRepeatUnits
  where
    mostConstrained = getMostConstrainedChunk (length . head $ xs) xs
    candidateRepeatUnits = mkCandidateRepeatUnits mostConstrained

chunksMatch :: [Char] -> [Char] -> Bool
chunksMatch xs ys = and . zipWith charsMatch xs $ ys
  where
    charsMatch :: Char -> Char -> Bool
    charsMatch '?' _ = True
    charsMatch _ '?' = True
    charsMatch x y = x == y

mkCandidateRepeatUnits :: [Char] -> [[Char]]
mkCandidateRepeatUnits ('?' : xs) = [x : ys | x <- "roygbv", ys <- mkCandidateRepeatUnits xs]
mkCandidateRepeatUnits (x : xs) = [x : ys | ys <- mkCandidateRepeatUnits xs]
mkCandidateRepeatUnits [] = [[]]
