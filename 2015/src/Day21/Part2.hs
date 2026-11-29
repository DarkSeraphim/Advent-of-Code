{-# LANGUAGE TupleSections #-}
module Day21.Part2 (solve) where
import Text.Printf (printf)
import Text.Parsec (endOfLine, string)
import Helpers.Parsec (Parser, number, parseInput)

data Character = Character {hp :: Int, damage :: Int, armor :: Int}
data Item = Item { cost :: Int, damageMod :: Int, armorMod :: Int }
  deriving Eq

characterP :: Parser Character
characterP = do
  _ <- string "Hit Points: "
  hp' <- number <* endOfLine
  _ <- string "Damage: "
  damage' <- number <* endOfLine
  _ <- string "Armor: "
  armor' <- number <* endOfLine
  return (Character hp' damage' armor')

you :: Character
you = Character 100 0 0

weaponItems :: [Item]
weaponItems =
  [
    Item 8 4 0,
    Item 10 5 0,
    Item 25 6 0,
    Item 40 7 0,
    Item 74 8 0
  ]

armorItems :: [Item]
armorItems =
  [
    Item 0 0 0,
    Item 13 0 1,
    Item 31 0 2,
    Item 53 0 3,
    Item 75 0 4,
    Item 102 0 5
  ]

rings :: [Item]
rings =
  [
    Item 25 1 0,
    Item 50 2 0,
    Item 100 3 0,
    Item 20 0 1,
    Item 40 0 2,
    Item 80 0 3
  ]

emptyItem :: Item
emptyItem = Item 0 0 0

ringItems :: [(Item, Item)]
ringItems = none : oneItem ++ twoItems
  where none = (emptyItem, emptyItem)
        oneItem = map (emptyItem,) rings
        twoItems = concatMap (filter (uncurry (/=)) . (\r -> map (r,) rings)) rings

itemCombos :: [[Item]]
itemCombos = [[w, a, ra, rb] | w <- weaponItems, a <- armorItems, (ra, rb) <- ringItems]

applyItem :: Character -> Item -> Character
applyItem c i = Character (hp c) (damage c + damageMod i) (armor c + armorMod i)

divUp :: Int -> Int -> Int
divUp n d = res + (if rem > 0 then  1 else 0)
  where (res,rem) = n `divMod` d

fight :: Character -> Character -> [Item] -> Bool
fight boss player items = playerHits >= bossHits
  where decked = foldl applyItem player items
        bossHit = max 1 $ damage decked - armor boss
        playerHit = max 1 $ damage boss - armor decked
        bossHits = divUp (hp boss) bossHit
        playerHits = divUp (hp player) playerHit

solve :: IO ()
solve = do
  boss <- parseInput characterP
  let possibleItems = filter (not . fight boss you) itemCombos
  let prices = map (sum . map cost) possibleItems
  printf "The least amount of gold you can spend to still win is %d\n" (maximum prices)
