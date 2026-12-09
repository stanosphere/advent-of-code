module Day8 where

import Data.Foldable (toList)
import Data.Sequence (Seq, (><))
import qualified Data.Sequence as S
import Text.Parsec as P (char, digit, lower, many1, string)
import Text.ParserCombinators.Parsec (Parser, parse)

data PuzzleInput = PI
  { _seed :: String,
    _pwdStart :: Int,
    _pwdLength :: Int
  }
  deriving (Show)

part1 :: IO String
part1 = do
  (PI seed pwdStart pwdLength) <- getInput
  return
    . take pwdLength
    . drop (pwdStart - 1)
    . toList
    . snd
    . until ((>= (pwdLength + pwdStart)) . S.length . snd) step
    $ (1, S.fromList seed)

part2 :: IO [Char]
part2 = do
  (PI seed pwdStart pwdLength) <- getInput
  let pwdStart' = pwdStart + 100000000000000
  let seedLength = length seed
  return
    . map ((seed !!) . getIndexInSeed seedLength)
    . take pwdLength
    $ [pwdStart' - 1 ..]

getIndexInSeed :: Int -> Int -> Int
getIndexInSeed seedLength i =
  if i < seedLength
    then i
    else getIndexInSeed seedLength . getSourceIndex $ (i - seedLength)

-- I'll put the derivation of this in the accompanying blog post
-- I got SO confused with indexes
getSourceIndex :: Int -> Int
getSourceIndex j = b * (b + 5) `div` 2 - j
  where
    b = floor (((sqrt . fromIntegral $ (8 * j + 1)) - 1) / 2)

step :: (Int, Seq a) -> (Int, Seq a)
step (n, xs) = (n + 1, (xs ><) . S.reverse . S.take n . S.drop (n - 1) $ xs)

getInput :: IO PuzzleInput
getInput = unsafeParse inputParser <$> readFile "./fixtures/input8.txt"

-- probably overkill but they're kind of fun to write!
inputParser :: Parser PuzzleInput
inputParser =
  PI
    <$> (P.string "Seed: " *> P.many1 P.lower <* P.char '\n')
    <*> (P.string "Password start: " *> intParser <* P.char '\n')
    <*> (P.string "Password length: " *> intParser <* P.char '\n')
  where
    intParser = read <$> P.many1 P.digit

unsafeParse :: Parser a -> String -> a
unsafeParse p s = case parse p "" s of
  Left res -> error . show $ res
  Right res -> res
