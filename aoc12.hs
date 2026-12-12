import Algorithm.Search (aStarAssoc)
import Data.List.Split (splitOn)
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Linear (V2 (..))

main :: IO ()
main = interact (show . solve . map (splitOn "\n\n") . splitOn "\n\n\n")

solve :: [[String]] -> Int
solve maps = pred $ fromJust $ routeRec 8 'T' (V2 (-1) 0) (V2 1 0)
 where
  size = length $ lines $ maps !! 0 !! 1
  roomName inp = inp !! 0 !! 6
  mundanes = M.fromList [(roomName inp, lines (inp !! 2)) | inp <- maps]
  recursive = M.fromList [(roomName inp, lines (inp !! 1)) | inp <- maps]
  nesw :: [V2 Int]
  nesw = [V2 0 (-1), V2 1 0, V2 0 1, V2 (-1) 0]
  pos (V2 x y) = V2 (scale x) (scale y)
  scale d = (size `div` 2) * (d + 1)
  dists =
    M.fromList
      [ (depth, rooms)
      | depth <- [0 .. 8 :: Int]
      , let rooms =
              M.fromList
                [ (room, inouts)
                | room <- M.keys mundanes
                , let inouts =
                        M.fromList
                          ( concat
                              [ [((i, o), d), ((o, i), d)]
                              | i <- nesw
                              , o <- nesw
                              , i < o
                              , Just d <- [if depth == 0 then route room i o else routeRec (depth - 1) room i o]
                              ]
                          )
                ]
      ]
  route room sd ed =
    let start = pos sd
        end@(V2 ex ey) = pos ed + ed
        m = mundanes M.! room
     in fst
          <$> aStarAssoc
            (\p -> [(p', 1) | d <- nesw, let p'@(V2 x' y') = p + d, (x' >= 0 && x' < size && y' >= 0 && y' < size && m !! y' !! x' == '.') || p' == end])
            (\(V2 x y) -> abs (x - ex) + abs (y - ey))
            (== end)
            start
  routeRec depth r sd ed =
    let start = pos sd
        end@(V2 ex ey) = pos ed + ed
        m = recursive M.! r
     in fst
          <$> aStarAssoc
            ( \(p@(V2 x y), s) ->
                let room = m !! y !! x
                 in [ ((p', s'), d)
                    | o <- nesw
                    , let p'@(V2 x' y') = p + o
                    , let s' = -o
                    , (x' >= 0 && x' < size && y' >= 0 && y' < size) || (p' == end && o == ed)
                    , Just d <- [M.lookup (s, o) (dists M.! depth M.! room)]
                    ]
            )
            (\((V2 x y), _) -> abs (x - ex) + abs (y - ey))
            (\(p, d) -> p == end && -d == ed)
            (start, sd)
