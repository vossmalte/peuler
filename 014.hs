import Data.List (maximumBy, compareLength)

collatz = takeWhile (>1) . iterate step

step :: Integral a => a -> a
step n
  | even n = div n 2
  | otherwise = 3*n+1

-- rather inefficient
longestCollatzSequenceUntil n = maximumBy (\(_,a) (_,b) -> if b>a then LT else GT) $ take n $ zip [1..] $ map ((+1) . length . collatz) [1..]

longestCollatzSequenceUntil' n = foldl' (flip compareLength) 0 
