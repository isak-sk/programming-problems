module Main where
import qualified Data.Graph as G
import qualified Data.Array as A

toSubList :: [Int] -> [[Int]]
toSubList [] = []
toSubList (x:xs) = take (x * 2) xs : toSubList (drop (x * 2) xs)

toPairs :: [Int] -> [(Int,Int)]
toPairs [] = []
toPairs xs =
  let [x,y] = take 2 xs
  in (x,y) : toPairs (drop 2 xs)

makeG :: [(Int,Int)] -> G.Graph
makeG ps = G.buildG (0, length ps - 1) edges
  where
    indexed = zip [0..] ps
    edges = [ (i,j) | (i,(xi,yi)) <- indexed
                    , (j,(xj,yj)) <- indexed
                    , i /= j, xi >= xj, yi >= yj ]

longestPath :: G.Graph -> Int
longestPath g
  | null (G.vertices g) = 0
  | otherwise = maximum [dfs v [] | v <- G.vertices g]
  where
    dfs v visited
      | v `elem` visited = 0
      | otherwise        = 1 + maximum (0 : [dfs w (v:visited) | w <- g A.! v])

main :: IO ()
main = do
  input <- getContents
  let nums = map read (words input) :: [Int]
      gra = map (makeG . toPairs) $ toSubList $ tail nums
      res = map longestPath gra
  mapM_ print res
