module Day02.Part2 (solve) where
import Text.Printf (printf)
import Text.Parsec (endOfLine, many1, noneOf)
import Helpers.Parsec (Parser, parseInput)
import Helpers.List (frequency, head', cycleN)
import Data.Map (findWithDefault)

routeP :: Parser String
routeP = many1 (noneOf "\r\n") <* endOfLine

waypoints :: String
waypoints = "roygbv"

findNext :: Char -> String -> Int -> Int
findNext c s i = if s !! (i `mod` length s) == c then i else findNext c s (i + 1)

walkRoute :: String -> String -> Int -> Int
walkRoute "" _ idx = idx
walkRoute _ [] _ = error "waypoints should be infinite"
walkRoute (r:rs) ws idx = walkRoute rs waypoints nextIdx
  where nextIdx = findNext r ws (idx + 1)

reconstructRoute :: String -> String
reconstructRoute rs = concatMap expand order
  where freq = frequency rs
        expand c = cycleN (findWithDefault 0 c freq) [c]
        order = head' waypoints :  reverse (drop 1 waypoints)

solve :: IO ()
solve = do
  route <- parseInput routeP
  let newRoute = reconstructRoute route
  printf "Lenght of the route should be %d\n" (walkRoute newRoute waypoints 0)
