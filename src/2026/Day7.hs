module Day7 where

import qualified Data.Map as M
import Text.Parsec as P (char, choice, digit, many1, sepBy, string, try, upper)
import Text.ParserCombinators.Parsec (Parser, parse)

type NodeId = String

type Coords = (Int, Int)

data NodeDescription
  = KnownPositionDesc Coords -- e.g. A is at 10606,13707
  | RelativeToDesc Coords NodeId -- e.g. B is +17,-161 from A
  | BetweenDesc NodeId NodeId -- e.g. D is between E and B
  deriving (Show)

data Node
  = KnownPosition Coords
  | RelativeTo Coords Node
  | Between Node Node
  deriving (Show)

part1 :: IO Coords
part1 = getPosition . buildAdt "SHOVEL" <$> getInput

part2 :: IO Coords
part2 = getPosition . buildAdt "X" <$> getInput

buildAdt :: NodeId -> M.Map NodeId NodeDescription -> Node
buildAdt nodeId nodeDescriptions = buildAdt' f (f nodeId)
  where
    f = (nodeDescriptions M.!)

-- probably some l33t combinator stuff I can do here instead
buildAdt' :: (NodeId -> NodeDescription) -> NodeDescription -> Node
buildAdt' _ (KnownPositionDesc coords) = KnownPosition coords
buildAdt' f (RelativeToDesc coords n) = RelativeTo coords (buildAdt' f (f n))
buildAdt' f (BetweenDesc n1 n2) = Between (buildAdt' f (f n1)) (buildAdt' f (f n2))

-- structurally very very similar to buildAdt'
getPosition :: Node -> Coords
getPosition (KnownPosition coords) = coords
getPosition (RelativeTo coords n) = coords `add` getPosition n
getPosition (Between n1 n2) = avg (getPosition n1) (getPosition n2)

add :: Coords -> Coords -> Coords
add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

avg :: Coords -> Coords -> Coords
avg (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

getInput :: IO (M.Map NodeId NodeDescription)
getInput = M.fromList . unsafeParse inputParser <$> readFile "./fixtures/input7.txt"

-- could defo do a better job of writing these parsers...
inputParser :: Parser [(NodeId, NodeDescription)]
inputParser = nodeDescriptionParser `P.sepBy` P.char '\n'
  where
    nodeDescriptionParser :: Parser (NodeId, NodeDescription)
    nodeDescriptionParser = P.choice . map P.try $ [knownPositionParser, relativeToParser, betweenParser]

    -- "A is at 10606,13707" -> ("A", KnownPositionDesc (10606, 13707))
    knownPositionParser = (,) <$> nodeIdParser <* P.string " is at " <*> (KnownPositionDesc <$> coordsParser)

    -- "B is +17,-161 from A" -> ("B", RelativeToDesc (+17,-161) "A")
    relativeToParser = (,) <$> nodeIdParser <* P.string " is " <*> (RelativeToDesc <$> coordsParser <* P.string " from " <*> nodeIdParser)

    -- "D is between E and B" -> ("D", BetweenDesc "E" "B")
    betweenParser = (,) <$> nodeIdParser <* P.string " is between " <*> (BetweenDesc <$> nodeIdParser <* P.string " and " <*> nodeIdParser)

    nodeIdParser :: Parser NodeId
    nodeIdParser = P.many1 P.upper

    coordsParser :: Parser Coords
    coordsParser = (,) <$> intParser <* P.char ',' <*> intParser

    -- needs to parse "78", "-5633", "+547" etc...
    intParser :: Parser Int
    intParser = P.choice [negIntParser, posIntParer, intParser']
      where
        negIntParser = negate <$ P.char '-' <*> intParser'
        posIntParer = P.char '+' *> intParser'
        intParser' = read <$> P.many1 P.digit

unsafeParse :: Parser a -> String -> a
unsafeParse p s = case parse p "" s of
  Left res -> error . show $ res
  Right res -> res