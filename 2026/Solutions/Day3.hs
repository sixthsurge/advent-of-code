import Data.Maybe (mapMaybe, catMaybes)

load :: String -> IO [[Bool]]
load f = (map (mapMaybe isFilled) . lines) <$> readFile f
  where isFilled '#' = Just True 
        isFilled '.' = Just False 
        isFilled _ = Nothing

p1 :: [[Bool]] -> Int
p1 grid = length squares
  where filledCells = [(i, j) | (i, row) <- (zip [0..] grid), (j, cell) <- (zip [0..] row), cell]
        squares = [(i1, j1) | (i1, j1) <- filledCells, (i2, j2) <- filledCells, i1 < i2 || j1 < j2, isSq i1 j1 i2 j2]
        isSq i1 j1 i2 j2 = di == dj && grid !! (i1 + di) !! j1 && grid !! i1 !! (j1 + dj)
          where di = i2 - i1
                dj = j2 - j1

p2 :: [[Bool]] -> Int
p2 grid = length (filter isEdgeOfSquare potentialEdges) `div` 2
  where 
    filledCells = [(i, j) | (i, row) <- (zip [0..] grid), (j, cell) <- (zip [0..] row), cell]
    potentialEdges = [(p1, p2) | p1 <- filledCells, p2 <- filledCells, p1 < p2]
    isEdgeOfSquare ((i1, j1), (i2, j2)) = sqa 
      where 
        di = i2 - i1
        dj = j2 - j1
        -- there two possible squares symmetric about the edge, but we only need 
        -- to check for one, as the other edge will check for the other.
        i3a = i1 + dj
        j3a = j1 - di
        i4a = i2 + dj
        j4a = j2 - di
        sqa = filled i3a j3a && filled i4a j4a

    filled i j = if i >= 0 && i < length grid then
                  let row = grid !! i in 
                    if j >= 0 && j < length row then row !! j else False
                  else False


