import Data.List (elemIndex, sortOn)

main :: IO ()
main = interact (show . part1 0 . part2)

part1 :: Int -> String -> Int
part1 n "" = n
part1 n (c : cs) = part1 (n + s') cs
 where
  Just p = c `elemIndex` "roygbv"
  s = (p - n + 600000000) `mod` 6
  s' = if s == 0 then 6 else s

part2 :: String -> String
part2 = sortOn (`elemIndex` "rvbgyo")