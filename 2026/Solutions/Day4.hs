import Data.Maybe (catMaybes, isJust, mapMaybe)
import Distribution.Utils.String (trim)

replaceAt i x xs = take i xs ++ [x] ++ drop (i + 1) xs

data Color = R | O | Y | G | B | V
  deriving Eq
data ColorOrQuestion = Col Color | Question

charColor :: Char -> Maybe ColorOrQuestion
charColor 'r' = Just (Col R)
charColor 'o' = Just (Col O)
charColor 'y' = Just (Col Y)
charColor 'g' = Just (Col G)
charColor 'b' = Just (Col B)
charColor 'v' = Just (Col V)
charColor '?' = Just Question
charColor _ = Nothing

load :: String -> IO [[ColorOrQuestion]]
load f = (map (mapMaybe charColor) . filter (not . (== 0) . length . trim) . lines) <$> readFile f

p1 :: [[ColorOrQuestion]] -> Int
p1 = sum . map findPattern
  where findPattern :: [ColorOrQuestion] -> Int
        findPattern colSeq = head (filter (canFindPattern colSeq) [1..])
        canFindPattern colSeq m = isJust (updatePattern 0 m (Just (take m (repeat Question))) colSeq)
        updatePattern _ _ pattern [] = pattern
        updatePattern _ _ Nothing _ = Nothing
        updatePattern i m (Just pattern) (nextCol : remainingCols) = 
          let p = i `mod` m in
          updatePattern (i + 1) m (resultingPattern p (pattern !! p) nextCol) remainingCols
              where resultingPattern _ (Col a) (Col b) | a == b = Just pattern
                    resultingPattern _ (Col a) Question = Just pattern
                    resultingPattern _ Question Question = Just pattern
                    resultingPattern p Question (Col a) = Just (replaceAt p (Col a) pattern)
                    resultingPattern _ _ _ = Nothing

p2 :: [[ColorOrQuestion]] -> Int
p2 a = p1 [concat a]
