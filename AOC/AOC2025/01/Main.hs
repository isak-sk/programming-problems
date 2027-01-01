module Day1 where
import Debug.Trace

parseRow :: String -> Int
parseRow [] = 0
parseRow ('L':xs) = -(read xs :: Int)
parseRow ('R':xs) = read xs :: Int

parse :: [String] -> [Int]
parse []     = []
parse (x:xs) = parseRow x : parse xs

calc :: [Int] -> Int -> Int
calc [] _         = 0
calc (x:xs) dial = traceShow dial $ -- traceshow enables us to see the value during something
  case (dial + x) `mod` 100 of
    0 -> 1 + calc xs 0
    v -> calc xs v

main :: IO ()
main = do
  input <- readFile "../inputs/d1.txt"
  print $ calc (parse $ lines input) 50
