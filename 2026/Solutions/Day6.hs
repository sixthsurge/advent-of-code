import qualified Data.Array.MArray as MArray
import qualified Data.Map as Map
import Data.Array.ST (runSTArray)
import Control.Applicative
import Data.Maybe (fromJust)
import Data.List (nub, delete, minimumBy, maximumBy, sortBy, uncons)
import Data.Function
import Data.Bits
import Debug.Trace (trace)

-- https://stackoverflow.com/questions/4978578/how-to-split-a-string-in-haskell
split :: (a -> Bool) -> [a] -> [[a]]
split p s = case dropWhile p s of 
    [] -> []
    s' -> w : split p s''
        where (w, s'') = break p s'

parse :: String -> [[Int]]
parse = map (map read) . map (split (\x -> x == '-' || x == ',')) . lines

load :: String -> IO [[Int]]
load f = parse <$> readFile f


p1 :: [[Int]] -> Int
p1 connections = head 
    $ map fst 
    $ filter ((== (w `div` 2, w `div` 2)). snd)
    $ solve connections
    where
        nodes = nub . concat $ connections
        w = round $ sqrt $ fromIntegral $ length nodes


p2 = orient . solve


orient :: [(Int, (Int, Int))] -> (Int, Int)
orient solution = (ox + dx * gx3, oy + dy * gy3)
    where
        -- linear system of 4 variables ox oy dx dy
        -- let gx be grid x and x be real x
        -- equations
        --   x1 = gx1 dx + ox
        --   x2 = gx2 dx + ox
        -- subtracting
        --   x1 - x2 = dx (gx1 - gx2)
        --   dx = (x1 - x2) / (gx1 - gx2)
        --   ox = x1 - dx * gx1
        (gx1, gy1) = fromJust $ lookup 1 solution
        (gx2, gy2) = fromJust $ lookup 2 solution
        (x1, y1) = (47, 30)
        (x2, y2) = (29, 59)

        dx = (x1 - x2) `div` (gx1 - gx2)
        dy = (y1 - y2) `div` (gy1 - gy2)
        ox = x1 - dx * gx1
        oy = y1 - dy * gy1

        (gx3, gy3) = fromJust $ lookup 2026 solution
            

solve :: [[Int]] -> [(Int, (Int, Int))]
solve connections = Map.toList $ fill connectionMap Map.empty
    where
        -- list of all nodes
        nodes = nub . concat $ connections

        -- map from nodes to all connected nodes
        connectionMap :: Map.Map Int [Int]
        connectionMap = foldl 
            (\m p -> let f = \(a, b) m -> Map.insert a (nub $ b : maybe [] id (Map.lookup a m)) m in f p (f (snd p, fst p) m))
            Map.empty 
            [(head connected, b) | connected <- connections, b <- drop 1 connected] 

        -- remove node from connection map
        removeNode node connectionMap = Map.fromList 
            $ map (\(k, v) -> (k, filter (/= node) v)) $ filter (\(k, _) -> k /= node) 
            $ Map.toList connectionMap

        w = round $ sqrt $ fromIntegral $ length nodes

        fill :: Map.Map Int [Int] -> Map.Map Int (Int, Int) -> Map.Map Int (Int, Int)
        fill remainingConnections settledPositions = 
            if Map.size remainingConnections == 0 then
                settledPositions
            else
                let 
                    -- number of undetermined neighbours
                    determinedness :: Int -> [Int] -> Int
                    determinedness node unsettledNeighbours = length (fromJust $ Map.lookup node connectionMap) - length unsettledNeighbours 

                    score node unsettledNeighbours = 
                        if Map.size settledPositions == 0 then 
                            if length unsettledNeighbours == 2 then 1 else 0
                        else
                            (determinedness node unsettledNeighbours) * 4 - length unsettledNeighbours

                    (nodeToSettle, unsettledNeighbours, _) = maximumBy (compare `on` (\(_, _, third) -> third))
                        $ map (\(n, c) -> (n, c, score n c)) 
                        $ Map.toList remainingConnections

                    settledNeighbours = filter (\x -> not $ x `elem` unsettledNeighbours) 
                        $ fromJust 
                        $ Map.lookup nodeToSettle connectionMap 

                    pos = 
                        case uncons settledNeighbours of
                            -- initial placement
                            Nothing -> (0, 0)
                            Just (neighbour, _) -> maximumBy (compare `on` (\(x, y) -> x + y)) $ filter isOk [(nx+i, ny+j) | i <- [-1, 0, 1], j <- [-1, 0, 1], (i == 0) `xor` (j == 0)]
                                where 
                                    (nx, ny) = fromJust $ Map.lookup neighbour settledPositions 
                                    isOk (x, y) = 
                                        -- within grid and not settled and neighbour of all neighbours
                                        x `elem` [0..w-1] && y `elem` [0..w-1] 
                                            && (not $ any ((== (x, y)) . snd) $ Map.toList settledPositions)
                                            && (all (\n -> isNeighbour (x, y) (fromJust $ Map.lookup n settledPositions)) settledNeighbours)
                                    isNeighbour (x1, y1) (x2, y2) = abs (x1 - x2) <= 1 && abs (y1 - y2) <= 1
                                

                 in fill (trace ("settled " ++ show nodeToSettle ++ " at " ++ show pos ++ " with " ++ show settledNeighbours) $ removeNode nodeToSettle remainingConnections) (Map.insert nodeToSettle pos settledPositions)
        

