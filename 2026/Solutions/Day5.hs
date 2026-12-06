import Text.Read (readMaybe)
import Data.Char (isDigit)
import Data.List (isPrefixOf, nub)
import Data.Maybe (fromJust)
import Control.Monad (when)
import qualified Data.Text as T
import qualified Data.Set as Set
import Numeric (showIntAtBase, showOct)

data Command
    = Append Int
    | Mul Int 
    | Div Int
    | Replace Int Int
    | ToOctal
    | Backspace
    deriving Show

-- https://stackoverflow.com/questions/4978578/how-to-split-a-string-in-haskell
split :: (a -> Bool) -> [a] -> [[a]]
split p s = case dropWhile p s of 
    [] -> []
    s' -> w : split p s''
        where (w, s'') = break p s'

-- https://stackoverflow.com/questions/7442892/repeatedly-applying-a-function-until-the-result-is-stable
converge :: (a -> a -> Bool) -> [a] -> a
converge p (x:ys@(y:_))
    | p x y     = y
    | otherwise = converge p ys

firstJust :: [a -> Maybe b] -> a -> Maybe b
firstJust (f : fs) x = 
    let y = f x in 
    case y of 
        Nothing -> firstJust fs x
        Just y' -> Just y'
firstJust [] _ = Nothing


dropEnd n xs = take (length xs - n) xs


parse :: String -> [Command]
parse = map parseEntry . entries
    where 
        entries s = map (dropEnd 1) $ split (== '[') $ filter (not . (== ' ')) $ s

        parseEntry = fromJust . firstJust [parseAppend, parseMul, parseDiv, parseReplace, parseOct, parseBksp]

        parseAppend x = Append <$> readMaybe x

        parseMul (first : rest) | first == '*' = Mul <$> readMaybe rest
        parseMul _ = Nothing

        parseDiv (first : rest) | first == '/' = Div <$> readMaybe rest
        parseDiv _ = Nothing

        parseReplace s = 
            if hasArrow then do
                f <- readMaybe first
                s <- readMaybe second
                pure (Replace f s) 
            else Nothing
            where 
                first = takeWhile isDigit s
                remaining = dropWhile isDigit s
                hasArrow = "->" `isPrefixOf` remaining
                second = drop 2 remaining

        parseOct s | s == "oct" = Just ToOctal
        parseOct _ = Nothing

        parseBksp s | s == "bksp" = Just Backspace
        parseBksp _ = Nothing


load f = parse <$> readFile f


apply :: Command -> Int -> Int 
apply (Append x) y = read $ show y ++ show x
apply (Mul x) y = y * x
apply (Div x) y = y `div` x
apply (Replace a b) y = read $ T.unpack $ T.replace (T.pack (show a)) (T.pack (show b)) $ T.pack $ show y
apply ToOctal y = read $ showOct y ""
apply Backspace y = (\x -> if length x == 0 then 0 else read x) $ dropEnd 1 $ show y


p1 :: [Command] -> Int
p1 = sum . possibilities 3 0
    where 
        possibilities :: Int -> Int -> [Command] -> [Int]
        possibilities 0 x _ = [x]
        possibilities depth x commands = nub 
            $ concatMap (\cmd -> 
                let y = apply cmd x
                in possibilities (depth - 1) y commands
            ) commands

p2 = sum . possibilities (Set.singleton 0)
    where 
        possibilities :: Set.Set Int -> [Command] -> Set.Set Int
        possibilities seen commands = converge (==) $ iterate (update commands) seen

        update :: [Command] -> Set.Set Int -> Set.Set Int
        update commands seen = Set.unions (map (\x -> applyAll commands x seen) $ Set.toList seen)

        applyAll :: [Command] -> Int -> Set.Set Int -> Set.Set Int
        applyAll commands x seen = Set.unions (map (\c -> applyOne c x seen) commands)

        applyOne :: Command -> Int -> Set.Set Int -> Set.Set Int
        applyOne command x seen =
            let y = apply command x in
            if y `Set.member` seen || (length $ show y) > 4  then 
                seen
            else 
                Set.insert y seen

