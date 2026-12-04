module Day04.Part1 (solve) where
import Text.Printf (printf)
import Helpers.Parsec (Parser, endBy1', parseInput)
import Text.Parsec (endOfLine, noneOf, many1)
import Data.List (nub)

barcodeP :: Parser String 
barcodeP = many1 (noneOf "\t\n")

barcodesP :: Parser [String]
barcodesP = barcodeP `endBy1'` endOfLine

match :: String -> String -> Bool
match    []  _ = True
match     _ [] = True
match (_:ps) ('?':ss) = match ps ss
match (p:ps) (s:ss) = p == s && match ps ss

isValidForBarCode :: String -> String -> Bool
isValidForBarCode      _  [] = True
isValidForBarCode prefix str = match' && isValidForBarCode prefix (drop len str)
  where len = min (length prefix) (length str)
        match' = match (take len prefix) (take len str)

combinations :: String -> String -> [String]
combinations _ [] = [[]]
combinations options (s:ss)
  | s == '?' = concatMap (\o -> map (o :) rec) options
  | otherwise = map (s :) rec 
  where rec = combinations options ss

getMinLength :: Int -> String -> Int
getMinLength i s
  | any (`isValidForBarCode` s) ps = i
  | otherwise = getMinLength (i + 1) s
    where ps = combinations (nub s) (take i s)

solve :: IO ()
solve = do
  barcodes <- parseInput barcodesP
  let res = sum $ map (getMinLength 1) barcodes
  printf "The sum of the minimum instructions is %d\n" res
