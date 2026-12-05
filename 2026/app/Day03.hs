module Day03 where

import qualified Data.Set as S
import Control.Monad (guard)

type Position = (Int, Int)

getTrees :: [String] -> S.Set Position
getTrees rows = S.fromList [ (r, c)
                           | (r, row) <- zip [0..] rows
                           , (c, ch)  <- zip [0..] row
                           , ch == '#' ]

allPairs :: [a] -> [(a, a)]
allPairs [] = []
allPairs (x:xs) = map (\y->(x,y)) xs ++ allPairs xs

countSquares :: (Int -> Bool) -> S.Set Position -> Int
countSquares pred s = length $ do
    ((r1, c1), (r2, c2)) <- allPairs $ S.toList s
    let dr = r2 - r1
    let dc = c2 - c1
    guard $ pred dr
    guard $ dc > 0
    guard $ (r1 + dc, c1 - dr) `S.member` s
    guard $ (r2 + dc, c2 - dr) `S.member` s
    
straightSquares = countSquares (==0)
rotatedSquares = countSquares (>=0)

day03 :: String -> IO ()
day03 path = do
    inp <- lines <$> readFile path
    let trees = getTrees inp
    print $ straightSquares trees
    print $ rotatedSquares trees

main :: IO ()
main = do
    putStrLn "\nTest"
    day03 "data/Day03Sample.txt"
    putStrLn "\nMain"
    day03 "data/Day03Main.txt"
