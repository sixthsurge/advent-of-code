import qualified Data.Map as Map
import Data.List (sortBy)
import Text.Read (readMaybe)
import Data.Maybe (mapMaybe)


calc :: (Int -> Int -> Ordering) -> [Int] -> Int
calc cmp entries = 
    let
        countEntry m e = Map.insert e ((maybe 0 id (Map.lookup e m)) + 1) m
        counts = Map.toList $ foldl countEntry Map.empty entries
        sort = sortBy $ \l r -> cmp (snd l) (snd r)
    in
        product $ map fst $ take 3 $ sort counts


load f = mapMaybe readMaybe . filter (not . (== 0) . length) . lines <$> readFile f
p1 = calc $ flip compare
p2 = calc compare
