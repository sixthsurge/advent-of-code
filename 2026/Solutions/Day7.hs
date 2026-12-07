import Data.Bits
import Data.Char (isUpper)
import Distribution.Utils.String (trim)
import Data.Function (on)
import Debug.Trace (trace)
import Data.Maybe
import Data.List (insert, nub, sort)
import qualified Data.Set as Set

data Clue 
    = At Int Int 
    | From Int Int String
    | Between String String 
    | Extrapolate String String
    | Is String
    deriving (Eq, Show)

parse :: String -> [(String, Clue)]
parse = map (toClue . trim) . filter ((/= 0) . length . trim) . lines
    where 
        toClue s = (defined, clue)
            where
                defined = takeWhile isUpper s
                rest = drop (length " is ") $ dropWhile isUpper s
                clue = case rest of
                    'a' : xs -> (\p -> At (fst p) (snd p)) $ parsePair $ drop (length "t ") xs
                    'b' : xs -> let (a, b) = deandify $ drop (length "etween ") xs in Between a b
                        where 
                            deandify s = 
                                let 
                                    first = takeWhile isUpper s
                                    second = drop (length first + length " and ") s
                                in (first, second)
                    _ -> 
                        let
                            p = takeWhile (/= ' ') rest
                            (i, j) = parsePair p
                            from = drop (length p + length " from ") rest
                         in 
                            From i j from
                        

                parsePair s = (read $ dropWhile (== '+') i :: Int, read $ dropWhile (== '+') j :: Int)
                    where 
                        i = takeWhile (/= ',') s
                        j = drop (length i + 1) s


load f = parse <$> readFile f

-- https://stackoverflow.com/questions/7442892/repeatedly-applying-a-function-until-the-result-is-stable
converge :: (a -> a -> Bool) -> [a] -> a
converge p (x:ys@(y:_))
    | p x y     = y
    | otherwise = converge p ys

solveFor clues = converge (==) $ iterate update []
    where 
        augmentedClues = 
            let 
                preUnification = upgradeFroms2 $ upgradeFroms $ concatMap augment clues 
                unifs = (concatMap (\(a, b) -> [(a, Is b)]) 
                    $ Set.toList $ converge (==) $ iterate (unifications preUnification) Set.empty)
            in preUnification ++ unifs

        update :: [(String, (Int, Int))] -> [(String, (Int, Int))]
        update knowledge = foldl tryApply knowledge augmentedClues

        tryApply :: [(String, (Int, Int))] -> (String, Clue) -> [(String, (Int, Int))]
        tryApply knowledge (node, clue) | isNothing (lookup node knowledge) = 
            let 
                new = case clue of
                    At i j -> Just $ (i, j)

                    From i j x -> 
                        do 
                            (i1, j1) <- lookup x knowledge 
                            pure (i + i1, j + j1)

                    Between a b -> 
                        do 
                            (i1, j1) <- lookup a knowledge 
                            (i2, j2) <- lookup b knowledge 
                            pure ((i1 + i2) `div` 2, (j1 + j2) `div` 2)

                    Extrapolate a b ->
                        do
                            (i1, j1) <- lookup a knowledge
                            (i2, j2) <- lookup b knowledge
                            pure (i1 + (i2 - i1) * 2, j1 + (j2 - j1) * 2)

                    Is a -> lookup a knowledge
            in
                case new of 
                     Nothing -> knowledge
                     Just x -> 
                        (node, x) : knowledge

        tryApply knowledge (node, clue) = knowledge

        consistent :: [(String, (Int, Int))] -> Bool
        consistent knowledge = all satisfied augmentedClues
            where 
                satisfied (a, At i j) = 
                    case 
                        do
                            pos <- lookup a knowledge
                            pure pos
                    of 
                        Nothing -> True
                        Just (i1, j1) -> (i1, j1) == (i, j)
                satisfied (a, From i j b) = 
                    case 
                        do
                            posA <- lookup a knowledge
                            posB <- lookup b knowledge
                            pure (posA, posB)
                    of 
                        Nothing -> True
                        Just ((ai, aj), (bi, bj)) -> ai == bi + i && bj == aj + j
                satisfied (a, Between b c) = 
                    case 
                        do
                            posA <- lookup a knowledge
                            posB <- lookup b knowledge
                            posC <- lookup c knowledge
                            pure (posA, posB, posC)
                    of 
                        Nothing -> True
                        Just ((ai, aj), (bi, bj), (ci, cj)) -> (ai == (bi + ci) `div` 2 && aj == (bj + cj) `div` 2)

                satisfied _ = True -- rest are derived so unneeded

        augment (a, At i j) = [(a, At i j)]
        augment (a, From i j b) = [(a, From i j b), (b, From (-i) (-j) a)]
        augment (a, Between c d) = 
            [
                (a, Between c d),
                (c, Extrapolate d a),
                (d, Extrapolate c a)
            ]
        augment a = [a]

        -- observation that if two names appear in otherwise equal rules then 
        -- they are the same
        -- did help, but not enough..
        unifications clues knownUnifications = Set.union knownUnifications $ Set.fromList $ concat [tryUnify c1 c2 | c1 <- clues, c2 <- clues, c1 /= c2]
            where 
                a `is` b = a == b || (a, b) `Set.member` knownUnifications
                tryUnify (a1, From i1 j1 b1) (a2, From i2 j2 b2) 
                    | i1 == i2, j1 == j2, b1 `is` b2
                    = [(a1, a2), (a2, a1)]
                tryUnify (a1, From i1 j1 b1) (a2, From i2 j2 b2) 
                    | i1 == i2, j1 == j2, a1 `is` a2
                    = [(b1, b2), (b2, b1)]
                tryUnify (a1, Between b1 c1) (a2, Between b2 c2)
                    | b1 `is` b2 && c1 `is` c2
                    = [(a1, a2), (a2, a1)]
                tryUnify (a1, Between b1 c1) (a2, Between b2 c2)
                    | a1 `is` a2 && c1 `is` c2
                    = [(b1, b2), (b2, b1)]
                tryUnify (a1, Between b1 c1) (a2, Between b2 c2)
                    | a1 `is` a2 && b1 `is` b2
                    = [(a1, a2), (a2, a1)]
                tryUnify _ _ = []

        -- observation that if A is N from O and B is K from O then A is (N-K) from B
        -- did not help.
        upgradeFroms clues = clues ++ concat [upgradeFrom c1 c2 | c1 <- clues, c2 <- clues, c1 /= c2]
            where
                upgradeFrom (a, From i1 j1 o1) (b, From i2 j2 o2) 
                    | o1 == o2 = [(a, From (i1 - i2) (j1 - j2) b)]
                upgradeFrom _ _ = []

        -- observation that if A is between B and C and B is N from C then A is N/2 from C and -N/2 from B
        upgradeFroms2 clues = clues ++ concat [upgradeFrom c1 c2 | c1 <- clues, c2 <- clues, c1 /= c2]
            where
                upgradeFrom (a, Between b c) (b1, From i j c1)
                    | b == b1 && c == c1 = [
                        (a, From (i `div` 2) (j `div` 2) c1),
                        (c1, From (-(i `div` 2)) (-(j `div` 2)) a),
                        (a, From (-(i `div` 2)) (-(j `div` 2)) b1),
                        (b1, From (i `div` 2) (j `div` 2) a)
                    ]
                upgradeFrom _ _ = []
