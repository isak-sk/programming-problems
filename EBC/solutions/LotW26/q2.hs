module Main where
import Data.Char (digitToInt)
import qualified Data.Graph as G
import Data.Graph (Graph)

compToEdge :: String -> G.Edge
compToEdge s = case s of
  [a, '<', b] -> (digitToInt a, digitToInt b)
  [a, '>', b] -> (digitToInt b, digitToInt a)
  _           -> error "invalid comp"

buildAdjG :: [String] -> Graph
buildAdjG comps =
  let edges = map compToEdge comps
      vertices = concatMap (\(a,b) -> [a,b]) edges
      bounds = (minimum vertices, maximum vertices)
  in G.buildG bounds edges

toNums :: [[Int]] -> [Int]
toNums = map (foldl (\acc d -> acc * 10 + d) 0)

main :: IO ()
main = do
  content <- map words <$> lines <$> readFile "../../inputs/lotw26/q2lotw.txt"
  print content
  let g   = map buildAdjG content
  let res = sum $ toNums $ map G.reverseTopSort $ map buildAdjG content
  print g
  putStrLn $ "res: " ++ show res
