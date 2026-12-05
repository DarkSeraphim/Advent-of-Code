module Day05.Part2 (solve) where
import Text.Printf (printf)
import Helpers.Parsec (Parser, number, parseInput, sepBy1', choice')
import Text.Parsec (char, string, endOfLine)
import Helpers.Input (readInt)
import Data.IntSet (IntSet, singleton, toList, notMember, insert)

data Button = Const Int | Mult Int | Div Int | Repl Int Int | Oct | Bksp

constP :: Parser Button
constP = Const <$> number

multP :: Parser Button
multP = Mult <$> (char '*' *> number)

divP :: Parser Button
divP = Div <$> (char '/' *> number)

replP :: Parser Button
replP = Repl <$> (number <* string "->") <*> number

octP :: Parser Button
octP = Oct <$ string "oct"

bkspP :: Parser Button
bkspP = Bksp <$ string "bksp"

buttonP :: Parser Button
buttonP = char '[' *> choice' [bkspP, octP, multP, divP, replP, constP]  <* char ']'

buttonsP :: Parser [Button]
buttonsP = (buttonP `sepBy1'` char ' ') <* endOfLine

replace :: Int -> Int -> Int -> Int
replace 0 0 r = r
replace 0 _ _ = 0
replace i s r = rec * 10 + (if m == s then r else m)
  where (d, m) = i `divMod` 10
        rec = if d > 0 then replace d s r else 0

press :: Int -> Button -> Int
press i (Const c) = i * 10 + c
press i (Mult c) = i * c
press i (Div c) = i `div` c
press i (Repl s d) = replace i s d 
press i Oct = readInt (printf "%o" i)
press i Bksp = i `div` 10

allPresses :: [Button] -> IntSet -> Int -> IntSet
allPresses buttons visited num = foldl (allPresses buttons) visited' next
  where next = filter (`notMember` visited) $ filter (<10000) $ map (press num) buttons
        visited' = foldl (flip insert) visited next

solve :: IO ()
solve = do
  buttons <- parseInput buttonsP
  let nums = sum $ toList $ allPresses buttons (singleton 0) 0 
  printf "All combinations up till 4 digits yields a sum of %d\n" nums
