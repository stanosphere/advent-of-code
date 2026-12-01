module Day1 where

import Data.List (sortOn)
import qualified Data.Map as M
import Data.Ord (Down (..))
import Utils.Grouping (frequencies)

part1 :: IO Int
part1 = product . take 3 . map fst . sortOn (Down . snd) . M.toList . frequencies <$> getInput

part2 :: IO Int
part2 = product . take 3 . map fst . sortOn (snd) . M.toList . frequencies <$> getInput

getInput :: IO [Int]
getInput = map read . lines <$> readFile "./fixtures/input1.txt"