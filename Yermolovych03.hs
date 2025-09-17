{-# OPTIONS_GHC -Wall #-}
module Yermolovych03 where

-- Задача 1 -----------------------------------------
sumPower :: Integer -> Integer -> Integer
sumPower m n = sumPowerHelper m n 1 0
  where
    sumPowerHelper m n i acc
      | i > n     = acc
      | otherwise = sumPowerHelper m n (i+1) (acc + m^i)

-- Задача 2 -----------------------------------------
trianglePas :: [[Integer]]
trianglePas = pascalHelper [[1]]
  where
    pascalHelper rows = head rows : pascalHelper (nextRow (head rows) : rows)
    nextRow row = [1] ++ [row!!i + row!!(i+1) | i <- [0..length row - 2]] ++ [1]

-- Задача 3 -----------------------------------------
rotate :: [Int] -> Int -> [Int]
rotate xs n = take len (drop n' (xs ++ xs))
  where
    len = length xs
    n' = if len == 0 then 0 else n `mod` len

-- Задача 4 -----------------------------------------
palindrom10 :: Int -> Int -> [Int]
palindrom10 n m = [x | x <- [(n+1)..(m-1)], show x == reverse (show x)]

-- Задача 5 -----------------------------------------
encode :: String -> [(Int, Char)]
encode [] = []
encode (x:xs) = let (same, rest) = spanEqual x xs
                in (length same + 1, x) : encode rest
  where
    spanEqual _ [] = []
    spanEqual c (y:ys)
      | c == y    = y : spanEqual c ys
      | otherwise = []

-- Задача 6 -----------------------------------------
goldbach :: Int -> (Int, Int)
goldbach n
  | n <= 2 || odd n = (0,0)
  | otherwise       = goldbachHelper (primesUpTo n)
  where
    primesUpTo m = [x | x <- [2..m], isPrime x]
    isPrime k = all (\d -> k `mod` d /= 0) [2..(k-1)]
    goldbachHelper [] = (0,0)
    goldbachHelper (x:xs) = case filter (\y -> x + y == n) (x:xs) of
                              (y:_) -> (x,y)
                              []    -> goldbachHelper xs

-- Задача 7 -----------------------------------------
maxComSuf :: String -> String -> Int
maxComSuf xs ys = maxSuffix (reverse xs) (reverse ys)
  where
    maxSuffix [] _ = 0
    maxSuffix _ [] = 0
    maxSuffix (a:as) (b:bs)
      | a == b    = 1 + maxSuffix as bs
      | otherwise = 0

-- Задача 8 -----------------------------------------
groupChar :: String -> [String]
groupChar [] = []
groupChar (x:xs) = let (same, rest) = spanEqual x xs
                    in (x:same) : groupChar rest
  where
    spanEqual _ [] = []
    spanEqual c (y:ys)
      | c == y    = y : spanEqual c ys
      | otherwise = []
