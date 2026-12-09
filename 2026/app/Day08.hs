module Day08 where

bruteForcePassw :: String -> String
bruteForcePassw seed = seed ++ (concatMap reverse xs)
    where tails = iterate (drop 1) $ bruteForcePassw seed
          xs = zipWith take [1..] tails

computePass :: String -> Int -> Int -> String
computePass seed start len = map pos [start..start+len-1]
    where seedLen = length seed
          pos :: Int -> Char
          isqrt = sqrt . fromIntegral
          pos i | i < seedLen = seed !! i
          pos i = let x = 1 + 8 * (i - seedLen)
                      g = floor $ (isqrt x - 1) / 2
                      j = i - seedLen - g * (g + 1) `div` 2
                   in pos (2 * g - j)

parseData :: [[String]] -> (String, Int, Int)
parseData [ ["Seed:", seed],
            ["Password", "start:", start],
            ["Password", "length:", len]
          ] = (seed, read start, read len)

day08 :: String -> IO ()
day08 path = do
    inp <- map words . lines <$> readFile path
    let (seed, start, len) = parseData inp
    putStr "Part 1 (Brute F.) : "
    print $ take len $ drop (start - 1) $ bruteForcePassw seed
    putStr "Part 1 (Computed) : "
    print $ computePass seed (start - 1) len
    putStr "Part 2 (Computed) : "
    print $ computePass seed (100000000000000+start-1) len

main :: IO ()
main = do
    putStrLn "\nTest"
    day08 "data/Day08Sample.txt"
    putStrLn "\nMain"
    day08 "data/Day08Main.txt"
