import Data.List (findIndex, inits1)
import Data.Maybe (fromJust, isNothing)

triangularNumbers = 1 : zipWith (+) triangularNumbers [2 ..]

-- alternative: map sum $ inits1 [1..]
isTriangular n = elem n $ takeWhile (<= n) triangularNumbers

-- a_n is a strict monotonic ascending sequence
-- if a_x is a ∆-number, we want to know the next ∆-number and how many steps it takes
-- algorithm idea: since a_x is triangular, we can lookup the closest larger ∆-number t
-- calculate d = t - a_x and determine if t is in the sequence a_n <=> d == sum $ take m triangularNumbers

(^!) :: (Num a) => a -> Int -> a
(^!) x n = x ^ n

squareRoot :: Integer -> Integer
squareRoot 0 = 0
squareRoot 1 = 1
squareRoot n =
  let twopows = iterate (^! 2) 2
      (lowerRoot, lowerN) =
        last $ takeWhile ((n >=) . snd) $ zip (1 : twopows) twopows
      newtonStep x = div (x + div n x) 2
      iters = iterate newtonStep (squareRoot (div n lowerN) * lowerRoot)
      isRoot r = r ^! 2 <= n && n < (r + 1) ^! 2
   in head $ dropWhile (not . isRoot) iters

triangularRoot x
  | rt ^ 2 == 8 * x + 1 = Just $ (rt - 1) `div` 2
  | otherwise = Nothing
  where
    rt = squareRoot (8 * x + 1)

triangle n = (n^2+n) `div` 2

distanceIsTriangular a b = isTriangular (b - a)

trianglesWithQuadraticDistanceCheck = quadraticFilter (3, 0, 1) (drop 2 triangularNumbers)
  where
    quadraticFilter (c, ai, tai) (x : xs)
      | isNothing trr = quadraticFilter (c, ai, tai) xs
      | otherwise = (c, ai, tai) : quadraticFilter (x, fromJust trr + ai, tai + 1) xs
      where
        trr = triangularRoot (x - c)

at = iterate next (3, 2, 0, 1)
  where
    next x@(t, ti, ai, ati) = nextHelper x
      where
        nextHelper (_, ti', _, _)
          | isNothing trr = nextHelper (t, nti, ai, ati)
          | otherwise = (candidate, nti,  fromJust trr + ai, ati + 1)
          where
            nti = ti'+1
            candidate = triangle nti
            trr = triangularRoot $ candidate - t
