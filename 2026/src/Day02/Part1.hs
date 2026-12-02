module Day02.Part1 (solve) where
import Text.Printf (printf)
import Text.Parsec (endOfLine, many1, noneOf)
import Helpers.Parsec (Parser, parseInput)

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


solve :: IO ()
solve = do
  route <- parseInput routeP
  printf "Lenght of the route should be %d\n" (walkRoute route waypoints 0)
