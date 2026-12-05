module Day05.Part1 (solve, replace) where
import Text.Printf (printf)
import Helpers.Parsec (Parser, number, parseInput, sepBy1', choice')
import Text.Parsec (char, string, endOfLine)
import Helpers.Input (readInt)
import Data.List (nub)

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

solve :: IO ()
solve = do
  buttons <- parseInput buttonsP
  -- There is probably a nicer way to express this, but I am lazy
  let buttons3 = [[a, b, c] | a <- buttons, b <- buttons, c <- buttons]
      buttons2 = [[a, b] | a <- buttons, b <- buttons]
      buttons1 = [[a] | a <- buttons]
      buttons0 = [[]]
      allButtons = buttons0 ++ buttons1 ++ buttons2 ++ buttons3
  let nums = sum $ nub $ map (foldl press 0) allButtons
  printf "All combinations yield a sum of %d\n" nums
