import Data.Maybe (mapMaybe)
import Data.List (delete, maximumBy)
import Data.Function (on)


load f = mapMaybe charValue <$> readFile f
    where 
        charValue 'r' = Just 0
        charValue 'o' = Just 1
        charValue 'y' = Just 2
        charValue 'g' = Just 3
        charValue 'b' = Just 4
        charValue 'v' = Just 5
        charValue _ = Nothing

-- we live in integers mod 6
-- starting at i
-- want to move to next 6 * n + nextColor
-- two cases:
--   - before in current cycle:
--     012345
--     ^o  ^d
--     move d - o
--   - after in currenet cycle
--     012345
--     ^d  ^o
--     move 6 - o + d
dist position nextColor = 
    let positionInCycle = position `mod` 6 in 
        if positionInCycle < nextColor 
        then 
            -- before case 
            nextColor - positionInCycle
        else
            -- after case
            6 - positionInCycle + nextColor

p1 colors = 
    let
        moveToNext position nextColor =
            position + dist position nextColor
    in
        foldl moveToNext 0 colors

                
p2 colors = 
    let
        walk position [] = position
        walk position remainingColors = 
            let
                bestColor = maximumBy (compare `on` dist position) remainingColors
            in
                walk (position + dist position bestColor) (delete bestColor remainingColors)
    in
        walk 0 colors 

