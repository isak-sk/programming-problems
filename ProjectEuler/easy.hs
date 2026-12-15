{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Euler where

import Data.List (permutations)

-- ==================================

-- lazy infinite list of fibonacci sequence
fibs :: [Int]
fibs = 1 : 2 : zipWith (+) fibs (tail fibs)

-- ===================================

probZero :: Integer
probZero = sum $ filter odd $ take 942000 [n^2 | n <- [1..]]

probOne :: Int
probOne = sum $ [x | x <- [0..999], x `mod` 3 == 0 || x `mod` 5 == 0]

probTwo :: Int
probTwo = sum $ filter even $ takeWhile (< 4000000) fibs

prob3 :: Integer
prob3 = solve 600851475143 2
  where
    solve :: Integer -> Integer -> Integer
    solve num d
      | d * d > num      = num
      | num `mod` d == 0 = solve (num `div` d) d
      | otherwise        = solve num (d + 1)
