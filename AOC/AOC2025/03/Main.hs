module Main where
import Data.List (tails)

makeJolt :: String -> Int
makeJolt s = maximum [read [a,b] | (a:rest) <- tails s, b <- rest]

largest :: Int -> String -> String
largest n s
  | n == 0 = ""
  | otherwise = maximum [c:largest (n-1) rest | (c:rest) <- tails s, length rest >= n - 1]

main :: IO ()
main = do
  input <- lines <$> readFile "../inputs/d3.txt"
  let p1 = sum $ map makeJolt input
  let p2 = map (largest 12) input
  print p1
  print $ p2
