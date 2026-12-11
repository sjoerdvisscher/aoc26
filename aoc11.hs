import Data.Set qualified as Set

main :: IO ()
main = interact (show . part2 . lines)

part1 :: [String] -> Int -> Int
part1 code = run code
 where
  run :: [String] -> Int -> Int
  run [] acc = acc
  run (c : cs) acc = run cs acc''
   where
    ws = words c
    acc' = case take 5 ws of
      ["acc", "=", "acc", "+", x] -> acc + read x
      ["acc", "=", x, "-", "acc"] -> read x - acc
      _ -> error c
    acc'' = case drop 5 ws of
      [] -> acc'
      ["if", "acc", ">", x] -> if acc > read x then acc' else acc
      ["if", "acc", "<", x] -> if acc < read x then acc' else acc
      _ -> error c

part2 :: [String] -> Int
part2 code = run (reverse code) (Set.singleton (2026, 2027))
 where
  run :: [String] -> Set.Set (Int, Int) -> Int
  run [] acc = sum $ map (\(x, y) -> y - x) $ Set.toList acc
  run (c : cs) acc = run cs acc'
   where
    ws = words c
    op = case take 5 ws of
      ["acc", "=", "acc", "+", read -> v] -> Set.map (\(x, y) -> (x - v, y - v))
      ["acc", "=", read -> v, "-", "acc"] -> Set.map (\(x, y) -> (v - (y - 1), v - x + 1))
      _ -> error c
    acc' = case drop 5 ws of
      [] -> op acc
      ["if", "acc", ">", read -> x] -> case (splitRng (x + 1) acc, splitRng (x + 1) (op acc)) of
        ((l, _), (_, r)) -> union l r
      ["if", "acc", "<", read -> x] -> case (splitRng x (op acc), splitRng x acc) of
        ((l, _), (_, r)) -> union l r
      _ -> error c
  splitRng i m = case Set.split (i, minBound) m of
    (Set.maxView -> Just ((x, y), l), r) | y > i -> (Set.insert (x, i) l, Set.insert (i, y) r)
    p -> p
  union l r = case (Set.maxView l, Set.minView r) of
    (Just ((l1, l2), ls), Just ((r1, r2), rs)) | l2 == r1 -> Set.unions [ls, Set.singleton (l1, r2), rs]
    _ -> l `Set.union` r
