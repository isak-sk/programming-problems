module Main where

isWhole :: (RealFrac a) => a -> Bool
isWhole x = x == fromIntegral (round x)

solvep1 :: Int -> Int -> Int
solvep1 acc n
  | isWhole (sqrt (fromIntegral n)) = acc
  | otherwise                       = solvep1 (acc + 1) (n + 1)

-- 4n - 4 = cost for frame
solvep2 :: Int -> Int
solvep2 p = check 3
  where
    check n
      | 4 * n - 4 >= p = (4 * n - 4) - p
      | otherwise = check (n + 1)


solvep3 :: Int -> Int -> Int
solvep3 acc n
  | isWhole (sqrt (fromIntegral (n+1))) && odd (n + 1) = acc
  | otherwise = solvep3 (acc + 1) (n+1)

parse :: [String] -> [Int]
parse = concatMap (\line -> read ("[" ++ line ++ "]"))

main :: IO ()
main = do
  content <- parse <$> lines <$> getLine
  --let p1 = sum $ map (solvep1 0) content
  --let p2 = sum $ map solvep2 content
  let p3 = sum $ map (solvep3 0) content
  --print $ "part 1: " ++ show p1
  --print $ "part 2: " ++ show p2
  print $ "part 3: " ++ show p3
