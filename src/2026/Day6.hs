module Day6 where

import Data.List.Extra (nub)
import qualified Data.Map as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Text.Parsec as P (char, digit, many1, sepBy)
import Text.ParserCombinators.Parsec (Parser, parse)
import Utils.Grouping (groupMap)

-- so _current is like the "corner" that we're at
-- and _prev is the previous nodes we visited, should only need 2 at a time (zero for the starting corner)
data WalkState = WS
  { _current :: Int,
    _prev :: S.Set Int
  }
  deriving (Show)

data Direction = U | D | L | R

type Coords = (Int, Int)

-- the corner a ring starts at, and the neighbour that gets placed to its right
type StartingNodeIds = (Int, Int)

-- state for when I'm walking around a ring
data BoundaryState = BS
  { _nodeId :: Int,
    _coords :: Coords,
    _direction :: Direction,
    _assigned :: M.Map Int Coords,
    _unassigned :: S.Set Int
  }

-- state between placing rings
data RingState = RS
  { _neighbourMap :: NeighbourMap, -- this gets reduced as we place nodes
    _assignedNodes :: M.Map Int Coords,
    _ringStartCoords :: Coords,
    _startingNodes :: StartingNodeIds -- where the ring we're about to place starts
  }

type NeighbourMap = M.Map Int (S.Set Int)

part1 :: IO Int
part1 = do
  edges <- toEdgeList <$> getInput
  let neighbourMap = mkNeighbourMap edges
  let nodeCount = length . nub . concatMap (\(x, y) -> [x, y]) $ edges
  let squareSize = sqrt' nodeCount
  let corner = head . getCorners $ neighbourMap
  return . _current . findCentre squareSize corner $ neighbourMap

part2 = do
  edges <- toEdgeList <$> getInput
  let allLights = assignAllNodes . mkNeighbourMap $ edges
  let relevantLights = M.fromList . map (\lightId -> (lightId, allLights M.! lightId)) $ [1, 2, 3, 2026]

  let transformations =
        [ id,
          -- rotations
          rotate90,
          rotate90 . rotate90,
          rotate90 . rotate90 . rotate90,
          -- reflections
          reflect,
          rotate90 . reflect,
          rotate90 . rotate90 . reflect,
          rotate90 . rotate90 . rotate90 . reflect
        ]

  return . mapMaybe (\t -> checkLights . M.map t $ relevantLights) $ transformations

-- places rings one by one
assignAllNodes :: NeighbourMap -> M.Map Int Coords
assignAllNodes neighbourMap =
  (_assignedNodes)
    . until
      ((<= 1) . M.size . _neighbourMap)
      placeRing
    $ RS neighbourMap M.empty (0, 0) (cornerId, firstNeighbourId)
  where
    -- choose some corner (will be 4 choices overall)
    cornerId = head . getCorners $ neighbourMap
    -- choose some first neighbour (will be 2 choices per corner)
    firstNeighbourId = S.findMin . (neighbourMap M.!) $ cornerId

-- place a single ring and work out the next starting node ids
placeRing :: RingState -> RingState
placeRing (RS neighbourMap assigned (x, y) startingNodeIds) =
  RS reducedNeighbourMap (M.union assigned assignedBoundary) (x + 1, y + 1) nextStartingNodeIds
  where
    assignedBoundary = assignNodesInRing startingNodeIds neighbourMap (x, y)
    reducedNeighbourMap =
      M.map (S.filter (`M.notMember` assignedBoundary))
        . foldl' (flip M.delete) neighbourMap
        . M.keys
        $ assignedBoundary
    nextStartingNodeIds = chooseStartingNodesForRing startingNodeIds neighbourMap reducedNeighbourMap

assignNodesInRing :: StartingNodeIds -> NeighbourMap -> Coords -> M.Map Int Coords
assignNodesInRing (cornerId, firstNeighbourId) neighbourMap (x, y) =
  _assigned
    . until (S.null . _unassigned) (placeNextNodeInRing neighbourMap)
    $ BS firstNeighbourId (x + 1, y) R assigned unassigned
  where
    boundaryNodeIds = getBoundaryNodes neighbourMap
    assigned = M.fromList [(cornerId, (x, y)), (firstNeighbourId, (x + 1, y))]
    unassigned = (S.delete cornerId) . (S.delete firstNeighbourId) $ boundaryNodeIds

-- this is a hot mess
chooseStartingNodesForRing :: StartingNodeIds -> NeighbourMap -> NeighbourMap -> StartingNodeIds
chooseStartingNodesForRing (prevStartingCorner, prevFirstNeighbour) neighbourMap reducedNeighbourMap =
  let cornerId =
        head
          . filter ((== 2) . S.size . S.intersection (neighbourMap M.! prevStartingCorner) . (neighbourMap M.!))
          . getCorners
          $ reducedNeighbourMap
      firstNeighbour =
        head
          . filter ((== 2) . S.size . S.intersection (neighbourMap M.! prevFirstNeighbour) . (neighbourMap M.!))
          . S.toList
          . getBoundaryNodes
          $ reducedNeighbourMap
   in (cornerId, firstNeighbour)

placeNextNodeInRing :: NeighbourMap -> BoundaryState -> BoundaryState
placeNextNodeInRing neighbourMap (BS nodeId coords direction assigned unassigned) =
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

-- this'll reflect on the line x = 0 (better known as the y axis)
-- call this `s`
reflect :: Coords -> Coords
reflect (x, y) = (-x, y)

-- so the 90 degree rotation matrix is something like
-- 0 -1
-- 1 0
-- call this `r`
rotate90 :: Coords -> Coords
rotate90 (x, y) = (-y, x)

-- so the 8 transforms would be
-- e, r, r^2, r^3, s, sr, sr^2, sr^3
-- one of them should give us

-- and I need to now check if my grid matches the one in the question
-- so I'll figure out what translation to apply to one coord, and see if the same translation works for others

translate :: Coords -> Coords -> Coords
translate (dx, dy) (x, y) = (x + dx, y + dy)

-- must be a function like -- Bool -> a -> Maybe a
checkLights :: M.Map Int Coords -> Maybe Coords
checkLights lights =
  if (translate translationVector (lights M.! 2) == (29, 59))
    && (translate translationVector (lights M.! 3) == (56, 35))
    then Just (translate translationVector (lights M.! 2026))
    else Nothing
  where
    (l1x, l1y) = lights M.! 1
    translationVector = (47 - l1x, 30 - l1y)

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