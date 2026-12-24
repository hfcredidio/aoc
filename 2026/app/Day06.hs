module Day06 where

import qualified Data.Map.Lazy as M
import qualified Data.Set as S
import qualified Data.Matrix as X
import Control.Monad (guard)
import Data.Maybe (isJust, fromJust, listToMaybe)

data Graph e = Graph { gAdj   :: M.Map e (S.Set e) } deriving (Eq, Ord, Show)

gNeighs :: Ord e => e -> Graph e -> S.Set e
gNeighs n (Graph adj) = adj M.! n


gNodes :: Graph a -> S.Set a
gNodes (Graph adj) = M.keysSet adj

gSize = S.size . gNodes
gNull = M.null . gAdj

gAdd :: Ord a => a -> a -> Graph a -> Graph a
gAdd a b (Graph adj) = Graph adj'
    where addA = M.insertWith S.union a (S.singleton b)
          addB = M.insertWith S.union b (S.singleton a)
          adj' = addA $ addB adj

gNeigh :: Ord e => e -> Graph e -> S.Set e
gNeigh e = (M.! e) . gAdj

gDegree :: Ord e => e -> Graph e -> Int
gDegree e = S.size . gNeigh e

gRemove :: Ord e => e -> Graph e -> Graph e
gRemove e g@(Graph adj) = Graph (M.delete e adj')
    where neighs = gNeigh e g
          adj' = foldl (\adj n -> M.adjust (S.delete e) n adj) adj neighs

gFromEdges :: Ord e => [(e, e)] -> Graph e
gFromEdges [] = Graph M.empty
gFromEdges ((k,v):xs) = let g = gFromEdges xs in gAdd k v g

sepBy :: Eq a => a -> [a] -> [[a]]
sepBy _ [] = []
sepBy a as = case span (/=a) as of
    (x, _:xs) -> x:sepBy a xs
    (x, []) -> [x]

parseEdges :: String -> [(Int, Int)]
parseEdges line = case sepBy '-' line of
    [src, rest] -> [(read src, read dst) | dst <- sepBy ',' rest]
    _ -> undefined

findCorners :: Ord e => Graph e -> [e]
findCorners (Graph adj) = [k | (k, v) <- M.toList adj, S.size v <= 2]

findCore :: Ord e => Graph e -> Maybe e
findCore g
    | gNull g      = Nothing
    | gSize g == 1 = S.lookupMin (gNodes g)
    | otherwise = findCore g'
    where g' = foldl (\g n -> gRemove n g) g (findCorners g)

--------------------------------------------------------------------------------

type Grid a = X.Matrix (Maybe a)
type Row = Int
type Col = Int

isSet :: Row -> Col -> Grid a -> Bool
isSet r c m = isJust $ m X.! (r, c)

isNotSet :: Row -> Col -> Grid a -> Bool
isNotSet r c = not . isNotSet r c

isInside :: Row -> Col -> Grid a -> Bool
isInside r c m =  0 < r && r <= side && 0 < c && c <= side
    where side = X.nrows m 

getLabeledNeighs :: Row  -> Col -> Grid a -> S.Set (Row, Col)
getLabeledNeighs r c m = S.fromList $ do
    (r', c') <- [(r-1,c),(r+1,c),(r,c+1),(r,c-1)]
    guard $ isInside r' c' m
    guard $ isSet r' c' m
    return (r', c')

getUnlabeledNeighs :: Row  -> Col -> Grid a -> [(Row, Col)]
getUnlabeledNeighs r c m = do
    (r', c') <- [(r-1,c),(r+1,c),(r,c+1),(r,c-1)]
    guard $ isInside r' c' m
    guard $ isNotSet r' c' m
    return (r', c')

catMaybesS :: Ord a => S.Set (Maybe a) -> S.Set a
catMaybesS = S.map (fromJust) . S.filter (isJust)

intersectionMapS :: (Ord a, Ord b) => (a -> S.Set b) -> S.Set a -> S.Set b
intersectionMapS f s = case S.minView (S.map f s) of
    Nothing -> S.empty
    Just (s, rest) -> S.foldl S.intersection s rest

getUnlabeledAdj :: Ord a => Row  -> Col -> Grid a -> Graph a -> S.Set a
getUnlabeledAdj r c m g = case m X.! (r, c) of
    Nothing -> S.empty
    Just a -> (gNeighs a g) `S.difference` labeled
    where labeled = catMaybesS $ S.map (m X.!) (getLabeledNeighs r c m)

fillPos :: (Show a, Ord a) => Row -> Col -> Graph a -> Grid a -> Grid a
fillPos r c g m | isJust $ m X.! (r, c) = m
fillPos r c g m = case S.toList (candidates ns) of
    [y] -> X.setElem (Just y) (r, c) m
    _ -> m
    where ns = getLabeledNeighs r c m
          candidates = intersectionMapS (\(r', c') -> getUnlabeledAdj r' c' m g)

fillGrid' :: (Show a, Ord a) => [(Row, Col)] -> Graph a -> Grid a -> Grid a
fillGrid' [] g m = m
fillGrid' ((r,c):q) g m | isJust $ m X.! (r, c) = fillGrid' q g m
fillGrid' ((r,c):q) g m = fillGrid' (q++[(r,c)]) g (fillPos r c g m)

fillGrid :: (Show a, Ord a) =>  Graph a -> Grid a -> Grid a
fillGrid g m = fillGrid' q g m
    where q = [(r, c) | r<-[1..n], c<-[1..n], m X.! (r, c) == Nothing]
          n = X.nrows m

completeGrid :: Grid a -> X.Matrix a
completeGrid m = X.mapPos (\_ (Just x) -> x) m

rotCoords :: (Row, Col) -> (Row, Col) -> (Row, Col)
rotCoords (ro, co) (r, c) = (co - c + ro, r - ro + co)

rotateGrid :: X.Matrix a -> X.Matrix a
rotateGrid m = X.mapPos (\pos _ -> m X.! rotCoords origin pos) m
    where (ro, co) = (X.nrows m + 1, X.ncols m + 1)
          origin = (round $ fromIntegral ro / 2, round $ fromIntegral co / 2)

getGrids :: Graph Int -> [X.Matrix Int]
getGrids g = transforms <*> [baseGrid]
    where side = floor . sqrt . fromIntegral $ gSize g
          emptyGrid = X.matrix side side (const Nothing)
          (corner:_) = findCorners g
          [n1, n2] = S.toList $ gNeighs corner g
          grid = X.setElem (Just corner) (1, 1) .
                 X.setElem (Just n1)     (1, 2) .
                 X.setElem (Just n2)     (2, 1) $
                 emptyGrid
          baseGrid = completeGrid $ fillGrid g grid
          rotations = take 4 $ scanl (.) id (repeat rotateGrid)
          transforms = (.) <$> [id, X.transpose] <*> rotations

xFind :: Eq a => a -> X.Matrix a -> Maybe (Row, Col)
xFind val m = listToMaybe $ take 1 [ (r, c) | r <- [1..n], c <- [1..n], m X.! (r, c) == val]
    where n = X.nrows m

day06 :: String -> (Row, Col) -> (Row, Col) -> (Row, Col) -> Int -> IO ()
day06 path (x1, y1) p2 p3 find = do
    g <- gFromEdges . concatMap parseEdges . lines <$> readFile path
    putStr "Part 1 : "
    print $ findCore g

    putStr "Part 2 : "
    mapM_ print $ do
            grid <- getGrids g
            let [Just (r1, c1), Just (r2, c2), Just (r3, c3)] = xFind <$> [1, 2, 3] <*> [grid]
            let (dr, dc) = (x1 - r1, y1 - c1)
                (r2', c2') = (r2 + dr, c2 + dc)
                (r3', c3') = (r3 + dr, c3 + dc)
            guard $ (r2', c2') == p2
            guard $ (r3', c3') == p3
            let Just (r, c) = xFind find grid
            return $ (r + dr, c + dc)

main :: IO ()
main = do
    putStrLn "\nTest"
    day06 "data/Day06Sample.txt" (11,20) (10,22) (12,20) 7
    putStrLn "\nMain"
    day06 "data/Day06Main.txt" (47,30) (29,59) (56,35) 2026
