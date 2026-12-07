module Day05 where

import qualified Data.Set as S
import Data.List (subsequences)
import Debug.Trace

data Button = Set Int
            | Mul Int
            | Div Int
            | Replace Char Char
            | Oct
            | Bksp
            deriving (Show)

parseButton :: String -> Button
parseButton ('[':d:']':[]) = Set (read $ pure d)
parseButton ('[':'*':d:']':[]) = Mul (read $ pure d)
parseButton ('[':'/':d:']':[]) = Div (read $ pure d)
parseButton ('[':x:'-':'>':y:']':[]) = Replace x y
parseButton "[oct]" = Oct
parseButton "[bksp]" = Bksp
parseButton b = error $ "Invalid button " ++ b

pressButton' :: Button -> Int -> Int
pressButton' (Set x) n = n * 10 + x
pressButton' (Mul x) n = n * x
pressButton' (Div x) n = n `div` x
pressButton' (Replace x y) n = read [ if d == x then y else d | d <- show n ]
pressButton' Bksp n = n `div` 10
pressButton' Oct 0 = 0
pressButton' Oct n = (pressButton' Oct (n `div` 8)) * 10 + (n `mod` 8)

pressButton :: Button -> Int -> Int
pressButton but x =
    let res = pressButton' but x
    in if res >= 10000 then x else res

findAllReachable' :: S.Set Int -> Int -> [Button] -> S.Set Int
findAllReachable' seen n btns =
    let seen' = S.insert n seen
        nxt = S.fromList $ pressButton <$> btns <*> [n]
        new = nxt `S.difference` seen'
    in if S.null new
        then seen'
        else foldl (\s n -> findAllReachable' s n btns) (S.union seen' nxt) new

findAllReachable = findAllReachable' S.empty 0

uniq :: Ord a => [a] -> [a]
uniq = S.toList . S.fromList

combinations :: Int -> [a] -> [[a]]
combinations 0 xs = [[]]
combinations n xs = combinations (n-1) xs ++ mapM (const xs) [1..n]

day05 :: String -> IO ()
day05 path = do
    x <- readFile path
    let btns = map parseButton (words x)
        triplets = combinations 3 btns
        press btns = foldl (flip pressButton) 0 btns
    putStr "Part 1 : "
    print $ sum . uniq $ map press triplets
    putStr "Part 2 : "
    print $ sum $ findAllReachable btns

main :: IO ()
main = do
    putStrLn "\nTest"
    day05 "data/Day05Sample.txt"
    putStrLn "\nMain"
    day05 "data/Day05Main.txt"
