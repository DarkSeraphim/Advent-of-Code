module Day01.Part1 (solve) where
import Text.Printf (printf)
import Helpers.Parsec (Parser, endBy1', number, parseInput)
import Text.Parsec (endOfLine)
import Helpers.List (frequency)
import Data.Map (toList)
import Data.List (sortOn)

numbersP :: Parser [Int]
numbersP = number `endBy1'` endOfLine

solve :: IO ()
solve = do
  numbers <- parseInput numbersP
  let freq = toList $ frequency numbers
  let ordered = map fst $ sortOn (negate . snd) freq
  printf "The product of the most frequent 3 is %d\n" (product (take 3 ordered))

