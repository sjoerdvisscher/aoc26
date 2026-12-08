main :: IO ()
main = interact (solve . map (last . words) . lines)

solve :: [String] -> String
solve [seed, spos, slen] = [go i | i <- take len [(pos - 1) ..]]
 where
  pos = 100000000000000 + read spos :: Int
  len = read slen :: Int
  l = length seed
  go i | i < l = seed !! i
  go i = go j
   where
    n = 1 + floor ((sqrt (1 + 8 * fromIntegral (i - l)) - 1) / 2 :: Double)
    b = l + n * (n - 1) `div` 2
    j = n - 1 + n - (i - b) - 1
solve _ = error "invalid input"
