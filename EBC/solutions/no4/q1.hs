import Data.Map (Map)
import qualified Data.Set as S
import Data.List (sort)

type Visited = S.Set Int

checkNext :: Int -> Int -> Visited -> Int
checkNext c n v
  | c - n >= 0 && S.notMember (c - n) v = c - n
  | otherwise = findForward (c + n)
  where
    findForward dest
      | S.member dest v = findForward (dest + 1)
      | otherwise = dest

moveOne :: Int -> Int -> Visited -> (Int, Visited)
moveOne curr next visited = (value, S.insert value visited)
  where
    value = checkNext curr next visited

moveAll :: [Int] -> (Int, Visited)
moveAll []     = (0, S.empty)
moveAll xs = go 0 xs (S.singleton 0)
  where
    go c []     vis = (c,vis)
    go c (n:ns) vis = let (c', vis') = moveOne c n vis in go c' ns vis'

parse :: [String] -> [[Int]]
parse = map (\line -> read ("[" ++ line ++ "]"))

getRes :: [(Int,Visited)] -> Int
getRes = sum . map fst

main :: IO ()
main = do
  content <- parse <$> lines <$> readFile "../../inputs/inputno4.txt"
  let results = map moveAll content
  print content
  print $ getRes results
