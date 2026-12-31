module Main where
import Data.List (sortOn, groupBy)
import Data.Function (on)

type Id   = Int
type Time = Int
type Part = Int

type Total = (Id, [(Part, Time)])

makeTotal :: [String] -> [(Id, [(Part, Time)])]
makeTotal xs = map groupEntries grouped
  where
    parsed               = map parseEntry xs
    grouped              = groupBy ((==) `on` fst) $ sortOn fst parsed
    groupEntries entries = (fst (head entries), map snd entries)

parseEntry :: String -> (Id, (Part, Time))
parseEntry x = (read ident, (read part, read time))
  where
    wx    = words x
    ident = drop 1 (dropWhile (/= '=') (wx !! 0))
    part  = drop 1 (dropWhile (/= '=') (wx !! 2))
    time  = drop 1 (dropWhile (/= '=') (wx !! 3))

sumPerId :: [Total] -> [(Int,Int)]
sumPerId [] = []
sumPerId (t:ts) = (id, (sum $ map snd sums)) : sumPerId ts
  where
    id   = fst t
    sums = snd t

sortPar :: [(Int,Int)] -> [(Int,Int)]
sortPar xs = sortOn snd xs

cSum :: Int -> [(Int,Int)] -> Int
cSum _ [] = 0
cSum acc (x:xs) = acc * s + cSum (acc + 1) xs
  where
    s = snd x

main :: IO ()
main = do
  input <- lines <$> readFile "../../inputs/lotw26/q4.txt"
  print $ cSum 1 $ sortPar $ sumPerId $ makeTotal input
