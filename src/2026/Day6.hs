module Day6 where

import Data.List.Extra (nub)
import qualified Data.Map as M
import qualified Data.Set as S
import Text.Parsec as P (char, digit, many1, sepBy)
import Text.ParserCombinators.Parsec (Parser, parse)
import Utils.Grouping (groupMap)

-- so _current is like the "corner" that we're at
-- and _prev is the previous nodes we visited, should only need 2 at a time (zero for the starting corner)
data WalkState = WS {_current :: Int, _prev :: S.Set Int} deriving (Show)

part1 :: IO Int
part1 = do
  edges <- toEdgeList <$> getInput
  let neighbourMap = M.map S.fromList . groupMap fst snd $ edges
  let nodeCount = length . nub . concatMap (\(x, y) -> [x, y]) $ edges
  let squareSize = sqrt' nodeCount
  let corner = fst . head . filter ((== 2) . length . snd) . M.toList $ neighbourMap
  return . _current . findCentre squareSize corner $ neighbourMap

findCentre :: Int -> Int -> M.Map Int (S.Set Int) -> WalkState
findCentre squareSize startingCorner neighbourMap =
  (!! stepsNeeded)
    . iterate (step neighbourMap)
    $ WS startingCorner S.empty
  where
    stepsNeeded = (squareSize - 1) `div` 2

-- the way I get `nextSingleton` is kinda janky tbh but should work
step :: M.Map Int (S.Set Int) -> WalkState -> WalkState
step neighbourMap (WS current prev) = WS nextSingleton nextPair
  where
    nextPair = S.difference (neighbourMap M.! current) prev
    nextSingleton = S.findMin . (S.delete current) . foldr1 S.intersection . S.map (neighbourMap M.!) $ nextPair

sqrt' :: Int -> Int
sqrt' = round . sqrt . fromIntegral

-- could maybe do a list comp or something instead?
-- oh and I include both directions to make downstream stuff a bit easier
toEdgeList :: [(Int, [Int])] -> [(Int, Int)]
toEdgeList = concatMap (\(x, ys) -> concatMap (\y -> [(x, y), (y, x)]) ys)

getInput :: IO [(Int, [Int])]
getInput = unsafeParse inputParser <$> readFile "./fixtures/input6.txt"

unsafeParse :: Parser a -> String -> a
unsafeParse p s = case parse p "" s of
  Left res -> error . show $ res
  Right res -> res

inputParser :: Parser [(Int, [Int])]
inputParser = lineParser `P.sepBy` P.char '\n'
  where
    -- "5-7,6,2" -> (5, [7,6,2])
    lineParser = (,) <$> intParser <* P.char '-' <*> intParser `P.sepBy` P.char ','

    -- "57" -> 57
    intParser = read <$> P.many1 P.digit