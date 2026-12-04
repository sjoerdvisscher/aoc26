import Data.Maybe (catMaybes)

main :: IO ()
main = interact (show . solve . concat . lines)

solve :: String -> Int
solve s = length $ head $ catMaybes [go (replicate n '?') s | n <- [1 ..]]
 where
  go m "" = Just m
  go (m : ms) (c : cs) = do
    m' <- match m c
    go (ms ++ [m']) cs
  match '?' c = Just c
  match m '?' = Just m
  match m c | m == c = Just m
  match _ _ = Nothing
