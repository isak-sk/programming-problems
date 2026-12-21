module Main where

main :: IO ()
main = do
  x <- readLn
  if (x > 2 && even x)
    then putStrLn "YES"
  else putStrLn "NO"
