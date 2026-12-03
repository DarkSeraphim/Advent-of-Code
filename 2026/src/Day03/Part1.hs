module Day03.Part1 (solve) where
import Text.Printf (printf)
import Helpers.Parsec (parseGridMaybe)
import Data.Map (Map, keys, fromListWith, findWithDefault, member)
import Helpers.Point (Point, getY, getX, newPoint)

treeP :: Char -> Maybe Char
treeP '#' = Just '#'
treeP  _  = Nothing

treeByY :: Map Point Char -> Map Int [Point]
treeByY grid = fromListWith (++) $ map (\p -> (getY p, [p])) (keys grid)

flipPoint :: Point -> Point
flipPoint p = newPoint (getY p) (getX p)

hasSquare :: Map Point a -> Point -> Point -> Bool
hasSquare points start neigh = (start + delta) `member` points && (neigh + delta) `member` points
  where delta = flipPoint $ neigh - start
        

countSquaresForStart :: Map Int [Point] -> Map Point a -> Point -> Int
countSquaresForStart yMap points start = length $ filter (hasSquare points start) ns
  where ns = filter (\p -> getX start < getX p) $ findWithDefault [] (getY start) yMap

countSquares :: Map Int [Point] -> Map Point a -> Int
countSquares yMap points = sum $ map (countSquaresForStart yMap points) (keys points)
  

solve :: IO ()
solve = do
  treeGrid <- parseGridMaybe treeP
  let byY = treeByY treeGrid
      res = countSquares byY treeGrid
  printf "There are %d squares in your forest" res
