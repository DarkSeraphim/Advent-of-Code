module Day20.Part2 (solve, divs) where
import Text.Printf (printf)
import Helpers.List (frequency)
import Data.Map (Map, toList)
import Helpers.Parsec (parseInput, number)
import Data.List (find)
import Data.Maybe (fromJust)

inc :: [Int]
inc = [4, 2, 4, 2, 4, 6, 2, 6]

factor :: Int -> Map Int Int
factor n = frequency list
  where list = factorList n

factorList :: Int -> [Int]
factorList n
  | even n = 2 : factorList (n `div` 2)
  | n `mod` 3 == 0 = 3 : factorList (n `div` 3)
  | n `mod` 5 == 0 = 5 : factorList (n `div` 5)
  | otherwise = wheel n 7 0

wheel :: Int -> Int -> Int -> [Int]
wheel n k i
  | k * k <= n = if n `mod` k == 0
      then
          k : wheel (n `div` k) k i
      else
          wheel n (k + inc !! i) (if i < 7 then i + 1 else 0)
  | n > 1 = [n]
  | otherwise = []

productOfFactors :: Map Int Int -> Int
productOfFactors factors = product $ map (uncurry f) (toList factors)
  where f _ 0 = 1
        f n p = n^p + f n (p - 1)

intSqrt :: Int -> Int
intSqrt x = round sqfx
  where fx = fromIntegral x :: Float
        sqfx = sqrt fx


divs :: Int -> [Int]
divs n = map (\x -> f x + g x) $ filter (\m -> n `mod` m == 0) $ take (intSqrt n) [1..]
  where f x = if x <= 50 then n `div` x else 0
        g x = if (n `div` x) <= 50 then x else 0



{-
  After 50 houses, the infinity stops. So we need to subtract those numbers * 11
  -}
solve :: IO ()
solve = do
  bound <- parseInput number
  let lowest = find (\n -> 11 * (sum (divs n)) >= bound) [2..bound]
  printf "The minimum house number was %d\n" (fromJust lowest)
