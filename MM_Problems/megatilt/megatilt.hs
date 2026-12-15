import Data.List (intercalate, transpose)

splitHash :: String -> [String]
splitHash s = case break (== '#') s of
  (a, []) -> [a]
  (a, _:rest) -> a : splitHash rest

rollLeft :: String -> String
rollLeft = intercalate "#" . map settle . splitHash
  where
    settle seg = replicate os 'O' ++ replicate (length seg - os) '.'
      where os = length (filter (== 'O') seg)

tiltWest, tiltEast, tiltNorth, tiltSouth :: [String] -> [String]
tiltWest = map rollLeft
tiltEast = map (reverse . rollLeft . reverse)
tiltNorth = transpose . tiltWest . transpose
tiltSouth = transpose . tiltEast . transpose

winds :: [[String] -> [String]]
winds = cycle [tiltNorth, tiltWest, tiltSouth, tiltEast]

run :: Int -> [String] -> [String]
run n grid = foldl (\k wind -> wind k) grid (take n winds)

contLeft :: [String] -> Int
contLeft = length . filter (== 'O') . concat

main :: IO ()
main = do
  input <- lines <$> readFile "../inputs/inputtilt.txt"
  print (contLeft (run 100 input))
