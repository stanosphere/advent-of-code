module Day9 where

import Data.Foldable (find)
import Data.List (tails)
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
findContiguousSubSequence target xs =
  case findWithIndex (>= target) . scanl (+) 0 $ xs of
    Just (i, s) | s == target -> take i xs
    _ -> findContiguousSubSequence target (drop 1 xs)
  where
    findWithIndex :: (a -> Bool) -> [a] -> Maybe (Int, a)
    findWithIndex p = find (p . snd) . zip [0 ..]

part1 :: IO (Maybe Int)
part1 = fmap last . find (not . isValid) . windows 26 <$> getInput "./fixtures/input9.txt"

-- takes 26 numbers and checks if the last number is the sum of any pair of the previous 25
isValid :: [Int] -> Bool
isValid xs = S.member (last xs) (getAllSums . take 25 $ xs)

getAllSums :: [Int] -> S.Set Int
getAllSums xs = S.fromList [x + y | (x : ys) <- tails xs, y <- ys]

getInput :: FilePath -> IO [Int]
getInput = fmap (map read . lines) . readFile
