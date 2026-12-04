import Control.Monad (zipWithM)
import Data.Maybe (catMaybes)

main :: IO ()
main = interact (show . solve . concat . lines)

solve :: String -> Int
solve s = fst $ head $ catMaybes [(n,) <$> go (replicate n '?') s | n <- [1 ..]]
 where
  go m "" = Just m
  go m s = do
    m' <- zipWithM match m s
    go m' (drop (length m) s)
  match '?' c = Just c
  match m '?' = Just m
  match m c | m == c = Just m
  match _ _ = Nothing
