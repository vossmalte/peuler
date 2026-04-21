import Data.List (find)
import Data.Maybe (fromJust)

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

isSquare n = squareRoot n ^ 2 == n

diophantine d x y = x ^ 2 - d * y ^ 2 == 1

solveable d x = let (q, r) = ((x ^ 2 - 1) `divMod` d) in (r == 0) && isSquare q

findMinimumXForD d = find (solveable d) [2 ..]

xs = map (fromJust . findMinimumXForD) $ filter (not . isSquare) [2 .. 1000]
