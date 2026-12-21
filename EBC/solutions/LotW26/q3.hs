import Data.Char (digitToInt)


parse :: String -> [(Int, Int)]
parse s = map (\(a,b) -> (digitToInt a, digitToInt b)) $ zip left right
  where
    (_,_:sp) = break (=='-') s
    (left, (_:right)) = break (== ' ') sp

parseRaw :: String -> (Int,Int)
parseRaw s = (read left, read right)
  where
    (_,_:sp) = break (=='-') s
    (left, _:right) = break (== ' ') sp

p1 :: [(Int, Int)] -> Int
p1 xs = sum $ map (\((a,b), c) -> b * (a ^ c)) $ zip (reverse xs) [0..]

p2 :: (Int,Int) -> [(Int,Int)]
p2 (x,y) = zip (map digitToInt (adjust (show y) (show x))) (map digitToInt (show y))
  where
  adjust target base = reverse $ take (length target) $ cycle $ reverse base

main :: IO ()
main = do
  input <- lines <$> readFile "../../inputs/lotw26/q3.txt"
  let parsed = map parse input
  print parsed
  let part1 = sum $ map p1 $ map parse input
  let part2 = sum $ map p1 $ map p2 $ map parseRaw input
  print part2
  print part1
