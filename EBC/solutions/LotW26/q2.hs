module Main where
import Data.Char (isSpace)
import Data.Map (Map)
import Data.List (foldl', sortBy)
import qualified Data.Map as M
import Data.Ord (comparing, Down (Down))

type N = Char
type Count = Int

type SortedM = Map Char Int

count :: SortedM -> String -> SortedM
count m x = case x !! 1 of
                  '>' -> M.insertWith (+) (x !! 0) 1 m
                  '<' -> M.insertWith (+) (x !! 2) 1 m

doLine :: [String] -> [Char]
doLine xs = map fst $ sortBy (comparing (Down . snd)) (M.toList result)
  where
    numbers = concatMap (\x -> [x !! 0, x !! 2]) xs
    initial = M.fromList [(n, 0) | n <- numbers]
    result = foldl' count initial xs

main :: IO ()
main = do
  content <- map words <$> lines <$> readFile "../../inputs/q2lotw.txt"
  print content
  let p1 = sum $ map read $ map doLine content :: Int
  let p2 = map doLine content
  putStrLn $ "part 1: " ++ show p1
  putStrLn $ "part 2: " ++ show p2
