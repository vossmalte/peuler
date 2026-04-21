import Data.List (minimumBy, find, permutations, inits1)
import Data.Ord (comparing)

primes = 2:filter sieve [3..]
  where sieve x = not $ foldl' (||) False $ map (\p -> 0==mod x p) $ takeWhile (\p -> p*p<=x) primes

gcdSteps = gcdStepsAcc 0
gcdStepsAcc n (a,b)
  | 0==b = n
  | otherwise = gcdStepsAcc (n+d) (b,m)
     where (d,m) = divMod a b

minMaxPotency n x = (fst . f . withSteps n . takeWhile (<=n) . iterate (*x)) x


-- how can we filter a lot of elements?
-- can we do smart list comprehension?
withSteps n = map (\m -> (m, gcdSteps (n,m)))

-- 2^39 -> 77 -> false

primePowers n = map (minMaxPotency n) $ takeWhile (\p -> p*p<n) primes
considerPermutation n = f . withSteps n . takeWhile (<n) . map product . inits1
candidates n = withSteps n [p | x <- primePowers n, y <- primePowers n, ]

allCandidates n = withSteps n [2..n-1]

f = minimumBy (comparing snd)

-- is a prime number
n = 1000000000039

solution = f $ allCandidates n

main = putStrLn $ show solution
