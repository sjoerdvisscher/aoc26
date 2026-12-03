import Data.List ((!?))
import Data.Set qualified as Set

main :: IO ()
main = interact (show . part2 . map (map fst . filter ((== '#') . snd) . zip [(0 :: Int) ..]) . lines)

part1 :: [[Int]] -> Int
part1 [] = 0
part1 (ts : tss) =
  sum
    [ 1
    | t1 <- ts
    , t2 <- ts
    , Just ts' <- [tss !? (t2 - t1 - 1)]
    , t1 `elem` ts'
    , t2 `elem` ts'
    ]
    + part1 tss

part2 :: [[Int]] -> Int
part2 tss =
  sum
    [ 1
    | (x1, y1) <- ps
    , (x2, y2) <- ps
    , x2 > x1
    , y2 >= y1
    , let dx = x2 - x1
    , let dy = y2 - y1
    , (x2 - dy, y2 + dx) `Set.member` s
    , (x1 - dy, y1 + dx) `Set.member` s
    ]
 where
  ps = [(x, y) | (y, xs) <- zip [(0 :: Int) ..] tss, x <- xs]
  s = Set.fromList ps
