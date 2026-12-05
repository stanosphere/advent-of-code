module Day4 where

import Control.Monad (foldM)
import Data.Foldable (find)
import Data.List.Extra (chunksOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Monoid (Sum (..))

part1 :: IO (Sum Int)
part1 = foldMap (Sum . getShortestSeq) <$> getInput

part2 :: IO Int
part2 = getShortestSeq . concat <$> getInput

getShortestSeq :: [Char] -> Int
getShortestSeq xs = fromMaybe len . find (isJust . mergeAllChunks . (`chunksOf` xs)) $ [1 .. len]
  where
    len = length xs

mergeAllChunks :: [[Char]] -> Maybe [Char]
mergeAllChunks [] = Nothing
mergeAllChunks xs = foldM mergeChunks (repeat '?') xs

mergeChunks :: [Char] -> [Char] -> Maybe [Char]
mergeChunks xs = sequence . zipWith mergeChars xs

mergeChars :: Char -> Char -> Maybe Char
mergeChars '?' y = Just y
mergeChars x '?' = Just x
mergeChars x y | x == y = Just x
mergeChars _ _ = Nothing

getInput :: IO [String]
getInput = lines <$> readFile "./fixtures/input4.txt"
