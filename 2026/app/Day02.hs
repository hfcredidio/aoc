module Day02 where

allPairs :: [a] -> [(a, a)]
allPairs xs = (curry id) <$> xs <*> xs

pairWise :: [a] -> [(a, a)]
pairWise = zip <*> tail

pairWiseDistances :: [a] -> [(a, a, Int)]
pairWiseDistances xs = [ (a, b, modDist i j) | ((a, i), (b, j)) <- allPairs $ zip xs [0..] ]
    where n = length xs
          modDist i j = if j > i then j - i else n + j - i

distFrom :: Eq a => [(a, a, Int)] -> a -> a -> Int
distFrom dists a b = head [ i | (a', b', i) <- dists , a == a', b == b' ]

maxDist :: Ord a => [(a, a, Int)] -> a -> [a] -> (Int, a)
maxDist dists src dsts = maximum [ (d, b) | (a, b, d) <- dists, a == src, b `elem` dsts ]

seqDistance :: Ord a => [(a, a, Int)] -> [a] -> Int
seqDistance dists = sum . map distFrom' . pairWise
    where distFrom' (a, b) = distFrom dists a b

remove1 :: Eq a => a -> [a] -> [a]
remove1 _ [] = []
remove1 y (x:xs) | x == y = xs
                 | otherwise = x:remove1 y xs

maxDistance :: (Show a, Ord a) => [(a, a, Int)] -> a -> [a] -> Int
maxDistance dists _ [] = 0
maxDistance dists curr left = val + maxDistance dists nxt left'
    where (val, nxt) = maxDist dists curr left
          left' = remove1 nxt left

day02 :: String -> IO ()
day02 path = do
    let unlist xs = (head xs, last xs)
        waypoints = "roygbv"
        distances = pairWiseDistances waypoints 

    rule <- head . lines <$> readFile path
    print $ seqDistance distances (head waypoints:rule)
    print $ maxDistance distances (head waypoints) rule

main :: IO ()
main = do
    putStrLn "\nTest"
    day02 "data/Day02Sample.txt"
    putStrLn "\nMain"
    day02 "data/Day02Main.txt"
