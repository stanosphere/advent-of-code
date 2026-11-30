module Day6 where

import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Text.Parsec as P (char, choice, digit, many1, string, try)
import Text.ParserCombinators.Parsec (Parser, parse)

type Coord = (Int, Int)

data CoordRange = CR Coord Coord deriving (Show)

data LightState = On | Off deriving (Show, Eq)

type GridState = M.Map Coord LightState

data Command
  = Turn LightState CoordRange
  | Toggle CoordRange
  deriving (Show)

data BrightnessChange = BC CoordRange Int
  deriving (Show)

type BrightnessGridState = M.Map Coord Int

part1 :: IO Int
part1 = M.size . M.filter (== On) . foldl' applyCommand (M.empty) <$> getInput

part2 :: IO Int
part2 = sum . foldl' applyBrightnessChange (M.empty) . map commandToBrightnessChange <$> getInput

applyBrightnessChange :: BrightnessGridState -> BrightnessChange -> BrightnessGridState
applyBrightnessChange gs (BC cr delta) = foldl' (changeBrightness) gs (coordsFromRange cr)
  where
    changeBrightness :: BrightnessGridState -> Coord -> BrightnessGridState
    changeBrightness gs' c = M.alter (Just . (\x -> max 0 (x + delta)) . fromMaybe 0) c gs'

commandToBrightnessChange :: Command -> BrightnessChange
commandToBrightnessChange (Toggle cr) = BC cr 2
commandToBrightnessChange (Turn Off cr) = BC cr (-1)
commandToBrightnessChange (Turn On cr) = BC cr 1

applyCommand :: GridState -> Command -> GridState
applyCommand gs (Turn l cr) = foldl' (setLight l) gs (coordsFromRange cr)
applyCommand gs (Toggle cr) = foldl' (toggleLight) gs (coordsFromRange cr)

toggleLight :: GridState -> Coord -> GridState
toggleLight gs c = M.alter (Just . flipLight . fromMaybe Off) c gs
  where
    flipLight On = Off
    flipLight Off = On

setLight :: LightState -> GridState -> Coord -> GridState
setLight ls gs c = M.insert c ls gs

coordsFromRange :: CoordRange -> [Coord]
coordsFromRange (CR (x1, y1) (x2, y2)) = [(x, y) | x <- [x1 .. x2], y <- [y1 .. y2]]

commandParser :: Parser Command
commandParser = P.choice . map P.try $ [toggleParser, turnParser]
  where
    -- parses strings like "toggle x1,y1 through x2,y2"
    toggleParser = Toggle <$ P.string "toggle " <*> coordRangeParser

    -- parses strings like "turn <on|off> x1,y1 through x2,y2"
    turnParser = Turn <$ P.string "turn " <*> lightStateParser <* P.char ' ' <*> coordRangeParser

    lightStateParser = P.choice . map P.try $ [On <$ P.string "on", Off <$ P.string "off"]
    coordRangeParser = CR <$> coordsParser <* P.string " through " <*> coordsParser
    coordsParser = (,) <$> intParser <* P.char ',' <*> intParser
    intParser = read <$> P.many1 P.digit

getInput :: IO [Command]
getInput = map (unsafeParse commandParser) . lines <$> readFile "./fixtures/input6.txt"

unsafeParse :: Parser a -> String -> a
unsafeParse p s = case parse p "" s of
  Left res -> error . show $ res
  Right res -> res