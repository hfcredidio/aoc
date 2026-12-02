module Day01 where

import Control.Monad ((<$!>))
import Data.List (sort)
import Data.Tuple (swap)

countSorted :: Eq a => [a] -> [(Int, a)]
countSorted [] = []
countSorted (x:xs) = case countSorted xs of
    [] -> [(1, x)]
    (c, y):cs | y == x -> (c+1, y):cs
    cs -> (1, x):cs

sortByCount :: Ord a => [a] -> [a]
sortByCount = map snd . sort . countSorted . sort

keep :: Int -> [a] -> [a]
keep n xs = drop (length xs - n) xs

prod :: [Int] -> Int
prod = foldl1 (*)

day01 :: String -> IO ()
day01 path = do
    ids <- map read . lines <$!> readFile path
    let idsByCount  = sortByCount ids
    putStr "Part1 : "
    print $ prod (keep 3 idsByCount)
    putStr "Part2 : "
    print $ prod (take 3 idsByCount)

main :: IO ()
main = do
    putStrLn "\nTest"
    day01 "data/Day01Sample.txt"
    putStrLn "\nMain"
    day01 "data/Day01Main.txt"
