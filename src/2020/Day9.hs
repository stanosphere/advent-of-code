module Day9 where

import Data.Foldable (find)
import Data.List (inits)
import Data.Maybe (fromJust)
import qualified Data.Set as S
  ( Set,
    fromList,
    member,
  )
import Utils.Grouping (windows)

part2 :: IO Int
part2 = do
  part1Answer <- fromJust <$> part1
  input <- getInput "./fixtures/input9.txt"
  return . getMaxPlusMin . findContiguousSubSequence part1Answer $ input

getMaxPlusMin :: [Int] -> Int
getMaxPlusMin xs = minimum xs + maximum xs

findContiguousSubSequence :: Int -> [Int] -> [Int]
findContiguousSubSequence target xs = case find ((>= target) . sum) . inits $ xs of
  Just res | sum res == target -> res
  _ -> findContiguousSubSequence target (drop 1 xs)

part1 :: IO (Maybe Int)
part1 = fmap last . find (not . isValid) . windows 26 <$> getInput "./fixtures/input9.txt"

-- takes 26 numbers and checks if the last number is the sum of any pair of the previous 25
isValid :: [Int] -> Bool
isValid xs = S.member (last xs) (getAllSums . take 25 $ xs)

getAllSums :: [Int] -> S.Set Int
getAllSums xs = S.fromList [(x + y) | (i, x) <- zipped, (j, y) <- zipped, i < j]
  where
    zipped :: [(Int, Int)]
    zipped = zip [0 ..] xs

getInput :: FilePath -> IO [Int]
getInput = fmap (map read) . fmap lines . readFile
