module Day04 where

import Data.List (tails)

skip :: Int -> [a] -> [a]
skip _ [] = []
skip n (x:xs) = x:skip n (drop (n-1) xs)

unzipList :: Int -> [a] -> [[a]]
unzipList n = map (skip n) . take n . tails

isUniq :: Eq a => [a] -> Bool
isUniq [] = True
isUniq [_] = True
isUniq (x:y:xs) = x == y && isUniq (y:xs)

testInstrSize :: String -> Int -> Bool
testInstrSize s n = all (isUniq . filter (/='?')) $ unzipList n s

minInstrSize :: String -> Int
minInstrSize s = head $ filter (testInstrSize s) [1..length s]

day04 :: String -> IO ()
day04 path = do
    rules <- lines <$> readFile path
    putStr "Part 1: "
    print $ sum $ map minInstrSize rules
    putStr "Part 2: "
    print $ minInstrSize (concat rules)

main :: IO ()
main = do
    putStrLn "\nTest"
    day04 "data/Day04Sample.txt"
    putStrLn "\nMain"
    day04 "data/Day04Main.txt"
