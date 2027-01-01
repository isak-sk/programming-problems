module Main where
import Data.List (sortOn, groupBy)
import Data.Ord (Down(..))
import Data.Function (on)

type Id   = Int
type Time = Int
type Part = Int
type PartAmount = Int

type Total = (Id, [(Part, Time)])

type TotalP2 = ((Id, PartAmount), [(Part,Time)])

makeTotal :: [String] -> [Total]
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
sortPar = sortOn snd

cSum :: Int -> [(Int,Int)] -> Int
cSum _ [] = 0
cSum acc (x:xs) = acc * s + cSum (acc + 1) xs
  where
    s = snd x

cSum2 :: [(Int,Int,Int)] -> Int
cSum2 xss = cSum 1 (map (\(x,_,z) -> (x,z)) xss )

addAm :: Total -> TotalP2
addAm (i,xs) = ((i, length xs), xs)

sortSumP2 :: [TotalP2] -> [(Id, Part, PartAmount)]
sortSumP2 l = map calc (sortOn key l)
  where
    key ((id, parts), xs) = (Down parts, sum (map snd xs))
    calc ((id, parts), xs) = (id, parts, sum (map snd xs))

main :: IO ()
main = do
  input <- lines <$> readFile "../../inputs/lotw26/q4.txt"
  let p2 = cSum2 $ sortSumP2 $ map addAm $ makeTotal input
    in print p2
  print $ cSum 1 $ sortPar $ sumPerId $ makeTotal input
