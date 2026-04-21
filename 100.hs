initial_b=707106781186+1
initial_n=1000000000000
inverse_sqrt_2=1/sqrt 2

next_b_n :: Integral a => (a, a) -> (a, a)
next_b_n (b,n)
  | fromIntegral b/fromIntegral (n+1)<inverse_sqrt_2 = (b+1,n+1)
  | otherwise = (b,n+1)

b_n_candidates = iterate next_b_n (initial_b, initial_n)

-- the second draft must have a probability for blue smaller than 1/sqrt 2
is_valid_b_n_candidate = (<inverse_sqrt_2) . floatingRatio . secondDraft

secondDraft (b,n) = (b-1,n-1)

reduceBlueFraction (b,n) = div (b*(b-1)) $ gcd (b*(b-1)) (n*(n-1)) 
reduceAllFraction (b,n) = div (n*(n-1)) $ gcd (b*(b-1)) (n*(n-1)) 

choose_two_blue_inverse_mod (b,n) = (n*(n-1)) `mod` (b*(b-1)) 

floatingRatio (b,n) = fromIntegral b / fromIntegral n

choose_two_blue_floating p = floatingRatio p * (floatingRatio $ secondDraft p)

differenceToPointFiveIsInsignificant x = 1e-13 > abs (x-0.5)
