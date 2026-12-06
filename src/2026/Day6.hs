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

data Direction = U | D | L | R

type Coords = (Int, Int)

-- so this is the first corner and its neighbour
type PrevStartingNodeIds = Maybe (Int, Int)

data BoundaryState = BS
  { _nodeId :: Int,
    _coords :: Coords,
    _direction :: Direction,
    _assigned :: M.Map Int Coords,
    _unassigned :: S.Set Int
  }

type NeighbourMap = M.Map Int (S.Set Int)

assignAllNodes :: NeighbourMap -> M.Map Int Coords
assignAllNodes neighbourMap = (\(_, x, _, _) -> x) . until (\(nm, _, _, _) -> M.size nm <= 1) (g neighbourMap) $ (neighbourMap, M.empty, (0, 0), Nothing)

g :: NeighbourMap -> (NeighbourMap, M.Map Int Coords, Coords, PrevStartingNodeIds) -> (NeighbourMap, M.Map Int Coords, Coords, PrevStartingNodeIds)
g fullNeighbourMap (neighbourMap, assigned, (x, y), prevStartingNodeIds) = (reducedNeighbourMap, M.union assigned assignedBoundary, (x + 1, y + 1), prevStartingNodeIds')
  where
    (assignedBoundary, prevStartingNodeIds') = assignBoundary prevStartingNodeIds fullNeighbourMap neighbourMap $ (x, y)
    reducedNeighbourMap =
      M.map (S.filter (`M.notMember` assignedBoundary))
        . foldl' (flip M.delete) neighbourMap
        . M.keys
        $ assignedBoundary

-- we need to be very careful in picking our corners I guess
assignBoundary :: PrevStartingNodeIds -> NeighbourMap -> NeighbourMap -> (Int, Int) -> (M.Map Int Coords, PrevStartingNodeIds)
assignBoundary prevStartingNodeIds fullNeighbourMap reducedNeighbourMap (x, y) = (_assigned . until (S.null . _unassigned) (f reducedNeighbourMap) $ (BS firstNeighbourId (x + 1, y) R assigned unassigned), Just (cornerId, firstNeighbourId))
  where
    boundaryNodeIds = getBoundaryNodes reducedNeighbourMap
    assigned = M.fromList [(cornerId, (x, y)), (firstNeighbourId, (x + 1, y))]
    unassigned = (S.delete cornerId) . (S.delete firstNeighbourId) $ boundaryNodeIds
    (cornerId, firstNeighbourId) = case prevStartingNodeIds of
      Nothing -> (head . getCorners $ reducedNeighbourMap, S.findMin . (reducedNeighbourMap M.!) $ cornerId)
      Just (prevStartingCorner, prevFirstNeighbour) -> chooseStartingNodes prevStartingCorner prevFirstNeighbour fullNeighbourMap reducedNeighbourMap -- need to use chooseStartingNodes here

chooseStartingNodes :: Int -> Int -> NeighbourMap -> NeighbourMap -> (Int, Int)
chooseStartingNodes prevStartingCorner prevFirstNeighbour fullNeighbourMap reducedNeighbourMap =
  let cornerId =
        head
          . filter ((== 2) . S.size . S.intersection (fullNeighbourMap M.! prevStartingCorner) . (fullNeighbourMap M.!))
          . getCorners
          $ reducedNeighbourMap
      firstNeighbour =
        head
          . filter ((== 2) . S.size . S.intersection (fullNeighbourMap M.! prevFirstNeighbour) . (fullNeighbourMap M.!))
          . S.toList
          . getBoundaryNodes
          $ reducedNeighbourMap
   in (cornerId, firstNeighbour)

f :: NeighbourMap -> BoundaryState -> BoundaryState
f neighbourMap (BS nodeId coords direction assigned unassigned) =
  BS nodeId' coords' direction' assigned' unassigned'
  where
    neighbours = neighbourMap M.! nodeId
    nodeId' = S.findMin . S.intersection unassigned $ neighbours
    direction' = newDirection (S.size neighbours) direction
    coords' = newCoords direction' coords
    assigned' = (M.insert nodeId' coords' assigned)
    unassigned' = S.delete nodeId' unassigned

newDirection :: Int -> Direction -> Direction
newDirection 3 d = d
newDirection 2 R = U
newDirection 2 U = L
newDirection 2 L = D
newDirection 2 D = R
newDirection _ _ = error "who ordered that?!"

newCoords :: Direction -> Coords -> Coords
newCoords R (x, y) = (x + 1, y)
newCoords U (x, y) = (x, y + 1)
newCoords L (x, y) = (x - 1, y)
newCoords D (x, y) = (x, y - 1)

-- choose a corner
-- choose smallest neighbour
-- walk around the grid to assign stuff
-- the light that appears at the bottom left corner for the next step will be fixed

part2 = do
  edges <- toEdgeList <$> getInput
  let neighbourMap = mkNeighbourMap edges
  let res = assignAllNodes neighbourMap
  print res

part1 :: IO Int
part1 = do
  edges <- toEdgeList <$> getInput
  let neighbourMap = mkNeighbourMap edges
  let nodeCount = length . nub . concatMap (\(x, y) -> [x, y]) $ edges
  let squareSize = sqrt' nodeCount
  let corner = head . getCorners $ neighbourMap
  return . _current . findCentre squareSize corner $ neighbourMap

getBoundaryNodes :: NeighbourMap -> S.Set Int
getBoundaryNodes = S.fromList . map fst . filter ((< 4) . length . snd) . M.toList

getCorners :: NeighbourMap -> [Int]
getCorners = map fst . filter ((== 2) . length . snd) . M.toList

findCentre :: Int -> Int -> NeighbourMap -> WalkState
findCentre squareSize startingCorner neighbourMap =
  (!! stepsNeeded)
    . iterate (step neighbourMap)
    $ WS startingCorner S.empty
  where
    stepsNeeded = (squareSize - 1) `div` 2

-- the way I get `nextSingleton` is kinda janky tbh but should work
step :: NeighbourMap -> WalkState -> WalkState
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

mkNeighbourMap :: [(Int, Int)] -> NeighbourMap
mkNeighbourMap = M.map S.fromList . groupMap fst snd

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