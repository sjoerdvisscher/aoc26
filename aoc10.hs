import Algorithm.Search (aStarAssoc)
import Data.List.Split (splitOn)
import Data.Maybe (fromJust)

main :: IO ()
main = interact (show . product . map (part2 . lines) . splitOn "\n\n")

part1 :: [String] -> Int
part1 m = sum [route (x + 1, 1) (x + w - 1, h - 1) | n <- [0 .. cnt - 1], let x = n * w]
 where
  cnt = length $ filter (== '@') $ m !! 1
  w = (length (m !! 0) - 1) `div` cnt
  h = length m - 1
  route :: (Int, Int) -> (Int, Int) -> Int
  route from to@(x2, y2) =
    fst
      $ fromJust
      $ aStarAssoc
        (\(x, y) -> [((x', y'), 1) | (dx, dy) <- [(0, 1), (0, -1), (1, 0), (-1, 0)], let x' = x + dx, let y' = y + dy, m !! y' !! x' /= '#'])
        (\(x1, y1) -> abs (x2 - x1) + abs (y2 - y1))
        (\p -> p == to)
        from

part2 :: [String] -> Int
part2 m = route $ unzip [((x + 1, 1), (x + w - 1, h - 1)) | n <- [0 .. cnt - 1], let x = n * w]
 where
  cnt = length $ filter (== '@') $ m !! 1
  w = (length (m !! 0) - 1) `div` cnt
  h = length m - 1
  route :: ([(Int, Int)], [(Int, Int)]) -> Int
  route (froms, tos) =
    fst
      $ fromJust
      $ aStarAssoc
        ( \ps ->
            map (,1) $
              filter
                (/= ps)
                [ [if m !! y' !! x' /= '#' then (x', y') else (x, y) | (x, y) <- ps, let x' = x + dx, let y' = y + dy]
                | (dx, dy) <- [(0, 1), (0, -1), (1, 0), (-1, 0)]
                ]
        )
        (\ps -> maximum (map abs $ zipWith (-) (map fst ps) (map fst tos)) + maximum (map abs $ zipWith (-) (map snd ps) (map snd tos)))
        (\ps -> ps == tos)
        froms
