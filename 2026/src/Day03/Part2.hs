module Day03.Part2 (solve) where
import Text.Printf (printf)
import Helpers.Parsec (parseGridMaybe)
import Data.Map (Map, keys, member)
import Helpers.Point (Point, getY, getX, newPoint)
import Debug.Trace (trace)
import Helpers.List (pairsOther)

treeP :: Char -> Maybe Char
treeP '#' = Just '#'
treeP  _  = Nothing

flipPoint :: Point -> Point
flipPoint p = newPoint (negate (getY p)) (getX p)

hasSquare :: Map Point a -> Point -> Point -> Bool
hasSquare points start neigh = (start + delta) `member` points && (neigh + delta) `member` points
  where delta = flipPoint $ neigh - start
        

countSquaresForStart :: Map Point a -> Point -> Int
countSquaresForStart points start = trace (printf "Point %s has %d squares" (show start) res) res  
  where ns = filter (\p -> getX start < getX p) $  filter (/= start) $ keys points
        res = length $ filter (hasSquare points start) ns


countSquares :: Map Point a -> Int
countSquares points = (length $ filter (uncurry $ hasSquare points) (pairsOther (keys points))) `div` 4
  

solve :: IO ()
solve = do
  treeGrid <- parseGridMaybe treeP
  let res = countSquares treeGrid
  printf "There are %d squares in your forest" res
