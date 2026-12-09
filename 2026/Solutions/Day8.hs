import Debug.Trace (trace)
p1 seed start len = take len $ drop (start - 1) $ head $ filter ((> start + len) . length) $ map fst $ iterate update (seed, 1)
--p1 seed start len = take 10 $ iterate update (seed, 1)
    where 
        update (password, n) = (password ++ reverse (take n $ drop (n - 1) password), n + 1)


{-
 part 2 - we need a fast form for the sequence

 let i be the index in the sequence after k
 the first thing i noticed is that step N contributes to i = triangle N to triangle N + N

 using this we can solve f i recursively (i cba to show derivation)
 -}

f k i =
    if i <= k then 
        i
    else 
        let 
            -- what n produced this value
            n = untriangle (i - k - 1) + 1
            -- what index into that sequence are we at
            j = i - (k + (triangle (n - 1)) + 1)
        in 
            -- reversed sequence that was copied
            f k (n + n - j - 1)

p2 seed start len = map (\x -> seed !! (fromIntegral x - 1)) $ map (f (toInteger $ length seed)) $ [start..(start+len)]


triangle :: Integer -> Integer
triangle x = x * (x + 1) `div` 2


untriangle :: Integer -> Integer
untriangle x = ((squareRoot $ 1 + 8 * x) - 1) `div` 2


-- from https://wiki.haskell.org/Generic_number_type#squareRoot
(^!) :: Num a => a -> Int -> a
(^!) x n = x^n
squareRoot :: Integer -> Integer
squareRoot 0 = 0
squareRoot 1 = 1
squareRoot n =
   let twopows = iterate (^!2) 2
       (lowerRoot, lowerN) =
          last $ takeWhile ((n>=) . snd) $ zip (1:twopows) twopows
       newtonStep x = div (x + div n x) 2
       iters = iterate newtonStep (squareRoot (div n lowerN) * lowerRoot)
       isRoot r  =  r^!2 <= n && n < (r+1)^!2
   in  head $ dropWhile (not . isRoot) iters
