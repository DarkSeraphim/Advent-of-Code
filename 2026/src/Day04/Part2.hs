module Day04.Part2 (solve) where
import Text.Printf (printf)
import Helpers.Parsec (Parser, endBy1', parseInput)
import Text.Parsec (endOfLine, noneOf, many1)
import Data.List (nub)
import Data.IntMap (fromList, IntMap, (!))
import Debug.Trace (trace)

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
isValidForBarCode prefix str = match'
  where repeated = cycle prefix
        match' = match repeated str

combinations :: IntMap Char -> String -> Int -> String -> String -> [String]
combinations idx options i instr barcode
  | i >= length instr = [[]]
  | s == '?' = maybe [] (concatMap (\c -> map (c :) rec)) wildcardOpts
  | otherwise = map (s :) rec
  where rec = combinations idx options (i + 1) instr barcode
        s = idx ! i
        wildcardOpts = findOptions idx i (length instr) barcode options


-- Zero is everything, more than one is conflict
findOptions :: IntMap Char -> Int -> Int -> String -> [Char] -> Maybe [Char]
findOptions idx i len s def =
  case length opts' of
    0 -> Just def
    1 -> Just opts'
    _ -> Nothing
  where opts = [idx ! k | j <- [0 .. length s], let k = j * len + i, k < length s]
        opts' = nub $ filter (/= '?') opts



getMinLength :: IntMap Char -> Int -> String -> Int
getMinLength idx i s
  | i > length s = error "no solution"
  | any (`isValidForBarCode` s) ps = i
  | otherwise = getMinLength idx (i + 1) s
  where ps = combinations idx (nub $ filter (/= '?') s) 0 (take i s) s

solve :: IO ()
solve = do
  barcodes <- parseInput barcodesP
  let barcode = concat barcodes
      idxMap = fromList (zip [0..] barcode)
      res = getMinLength idxMap 1 barcode
  printf "The sum of the minimum instructions is %d\n" res
