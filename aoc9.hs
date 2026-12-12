import Data.Foldable (Foldable (..))
import Data.Map qualified as M
import Data.Maybe (fromJust, fromMaybe)
import Data.Set qualified as S
import Data.Set qualified as Set
import Debug.Trace (trace)
import Linear (V2 (..), V4 (..))
import Prelude

main :: IO ()
main = interact (show . solve . lines)

solve :: [[Char]] -> Int
solve m = showRes $ sum [cost (res' M.! V2 x y) * (y + 1000 * (x - 1)) | y <- [1 .. h], x <- [1 .. w]]
 where
  w = length (head m)
  h = length m
  m' = [replicate (w + 2) '#'] ++ (map (\r -> "#" ++ r ++ "#") m) ++ [replicate (w + 2) '#']
  q0 = M.fromList [(V2 x y, c) | (y, r) <- zip [0 :: Int ..] m', (x, c) <- zip [0 :: Int ..] r]
  showRes i = let lns = [[res' M.! V2 x y | x <- [1 .. w]] | y <- [1 .. h]] in foldr trace i lns
  res q =
    floodFill
      uldr
      fill
      (M.!)
      M.insert
      (map fst $ filter ((== '.') . snd) $ M.toList q)
      (map fst $ filter ((/= '.') . snd) $ M.toList q)
      q
  res' :: M.Map (V2 Int) Char
  res' = go q0 where go q = if '.' `elem` q then go (res q) else q
  fill m p ns =
    if length allowed == 2
      then toChar M.! Set.fromList allowed
      else
        if length notAllowed == 2
          then toChar M.! (anyD Set.\\ Set.fromList notAllowed)
          else
            if length allowed == 1 && length notAllowed == 1
              then fromMaybe '.' $ M.lookup (anyD Set.\\ Set.fromList ((follow m p (allowed !! 0) - p) : notAllowed)) toChar
              else '.'
   where
    allowed = [d | (n, d) <- zip (toList ns) (toList uldr), Just opts <- [lookup n conns], S.member (-d) opts]
    notAllowed = [d | (n, d) <- zip (toList ns) (toList uldr), Just opts <- [lookup n conns], not (S.member (-d) opts)]
  follow m p' d =
    let p = p' + d
     in case m M.! p of
          '.' -> p
          c -> follow m p ((!! 0) . toList $ (fromJust $ lookup c conns) Set.\\ Set.singleton (-d))

anyD :: Set.Set (V2 Int)
anyD = S.fromList [u, d, l, r]

conns :: [(Char, Set.Set (V2 Int))]
conns = [('|', S.fromList [u, d]), ('-', S.fromList [l, r]), ('F', S.fromList [r, d]), ('7', S.fromList [l, d]), ('L', S.fromList [r, u]), ('J', S.fromList [l, u]), ('#', Set.empty)]

toChar :: M.Map (Set.Set (V2 Int)) Char
toChar = M.fromList [(s, c) | (c, s) <- conns]

cost :: Char -> Int
cost c = fromMaybe 0 $ lookup c [('|', 2), ('-', 3), ('F', 5), ('7', 7), ('L', 11), ('J', 13)]

u, l, d, r :: V2 Int
u = V2 0 (-1)
l = V2 (-1) 0
d = V2 0 1
r = V2 1 0

uldr :: V4 (V2 Int)
uldr = V4 u l d r

floodFill ::
  (Foldable dirs, Functor dirs, Num v, Ord v, Eq a) =>
  dirs v ->
  (m -> v -> dirs a -> a) ->
  (m -> v -> a) ->
  (v -> a -> m -> m) ->
  [v] ->
  [v] ->
  m ->
  m
floodFill dirs val get set starts visited = go (S.fromList starts) (S.fromList visited)
 where
  go (S.minView -> Nothing) _ m = m
  go (S.minView -> Just (x, xs)) vis m =
    if x `S.member` vis || old == new
      then go xs vis m
      else go (xs <> S.fromList (toList neighbors)) (S.insert x vis) (set x new m)
   where
    neighbors = fmap (+ x) dirs
    old = get m x
    new = val m x (fmap (get m) neighbors)