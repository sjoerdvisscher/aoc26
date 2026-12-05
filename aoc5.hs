import Data.Set qualified as Set
import Numeric (showOct)

main :: IO ()
main = interact (show . sum . solve . map (drop 1 . init) . words)

solve :: [String] -> [Int]
solve buttons = Set.toList $ go 3 Set.empty [0]
 where
  go :: Int -> Set.Set Int -> [Int] -> Set.Set Int
  -- go 0 s _ = s
  go n s vs = if null new then s else go (n - 1) total (Set.toList new)
   where
    more = Set.fromList [calc v b | b <- buttons, v <- vs]
    new = Set.filter (< 10000) (more Set.\\ s)
    total = s <> new
  calc v = \case
    "bksp" -> v `div` 10
    "oct" -> read (showOct v "")
    ['/', d] -> v `div` read [d]
    ['*', d] -> v * read [d]
    [c, '-', '>', d] -> read (map (\x -> if x == c then d else x) (show v))
    b -> v * 10 + read b
