import Data.List (findIndex, sortOn)
import Data.List.Split (splitOn)
import Data.Map qualified as M
import Data.Set qualified as S
import Linear (V2 (..), (*^))

main :: IO ()
main = interact (solve . map (map (splitOn ",") . splitOn "-") . lines)

solve :: [[[String]]] -> String
solve conns = show (mid (mid diamond), p, (pos "1", pos "2", pos "3", pos "2026"))
 where
  mid xs = xs !! (length xs `div` 2)
  g = M.unionsWith (<>) (conns >>= conn)
  conn [ls, rs] =
    [ M.fromList [(l, s) | l <- ls, let s = S.fromList rs]
    , M.fromList [(l, s) | l <- rs, let s = S.fromList ls]
    ]
  (m, _) = head $ sortOn snd (M.toList (M.map S.size g))
  diamond = go [] [m]
  go _ [] = []
  go ps cs = cs : go cs ns
   where
    ps' = S.fromList ps
    xs = map (\c -> g M.! c S.\\ ps') cs
    ns' = concat $ zipWith (\as bs -> S.toList (as `S.intersection` bs)) xs (drop 1 xs)
    ns =
      if null ns'
        then concatMap S.toList xs
        else
          S.toList (head xs S.\\ S.fromList (take 1 ns'))
            ++ ns'
            ++ S.toList (last xs S.\\ S.fromList (take 1 $ reverse ns'))
  p = affineMap (pos "1") (pos "2") (pos "3") (V2 47 30) (V2 29 59) (V2 56 35) (pos "2026")
  pos :: String -> V2 Double
  pos n = V2 (fromIntegral (x * 2 - length row + 1)) (fromIntegral y)
   where
    Just y = findIndex (n `elem`) diamond
    row = diamond !! y
    Just x = findIndex (== n) row

affineMap :: (Fractional a) => V2 a -> V2 a -> V2 a -> V2 a -> V2 a -> V2 a -> V2 a -> V2 a
affineMap p1 p2 p3 q1 q2 q3 p = q1 + l2 *^ (q2 - q1) + l3 *^ (q3 - q1)
 where
  V2 dx2 dy2 = p2 - p1
  V2 dx3 dy3 = p3 - p1
  V2 px py = p - p1
  det = dx2 * dy3 - dx3 * dy2
  l2 = (px * dy3 - py * dx3) / det
  l3 = (dx2 * py - dy2 * px) / det