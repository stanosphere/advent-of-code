module Day4 where

import Control.Monad (foldM)
import Data.List.Extra (chunksOf)
import Data.Maybe (isJust)
import Data.Monoid (Sum (..))

part1 :: IO (Sum Int)
part1 = foldMap (Sum . getShortestSeq) <$> getInput

part2 :: IO Int
part2 = getShortestSeq . concat <$> getInput

getShortestSeq :: [Char] -> Int
getShortestSeq xs = until (isJust . mergeAllChunks . (`chunksOf` xs)) (+ 1) (1)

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
