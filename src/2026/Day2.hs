module Day2 where

import Data.List (sortOn)
import qualified Data.Map as M

-- so this is the robot's current position and the total distance it has moved
-- maybe I should use type aliases or new types or something
type RobotState = (Char, Int)

part1 :: IO Int
part1 = snd . foldl' moveRobot ('r', 0) <$> getInput

part2 :: IO Int
part2 = snd . foldl' moveRobot ('r', 0) . sortOn (sortIndices M.!) <$> getInput
  where
    sortIndices = M.fromList (zip "rvbgyo" [0 ..])

moveRobot :: RobotState -> Char -> RobotState
moveRobot (currentPosition, totalDistanceMoved) nextPosition =
  (nextPosition, totalDistanceMoved + distance currentPosition nextPosition)

-- this is horrible isn't it
-- I guess I could store distances in a map or something
distance :: Char -> Char -> Int
distance from to =
  if from == to
    then 6
    else (distanceIndices M.! to - distanceIndices M.! from) `mod` 6
  where
    distanceIndices :: M.Map Char Int
    distanceIndices = M.fromList (zip "roygbv" [0 ..])

getInput :: IO String
getInput = readFile "./fixtures/input2.txt"