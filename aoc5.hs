import Data.Set qualified as Set
import Numeric (showOct)
import Text.Read (readMaybe)
import Text.Regex.TDFA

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
  calc v b =
    if b =~ "bksp"
      then v `div` 10
      else
        if b =~ "oct"
          then read (showOct v "")
          else case b =~ "/([0-9])" of
            (_ :: String, _ :: String, _ :: String, [d]) -> v `div` read d
            _ -> case b =~ "\\*([0-9])" of
              (_ :: String, _ :: String, _ :: String, [d]) -> v * read d
              _ -> case b =~ "([0-9])->([0-9])" of
                (_ :: String, _ :: String, _ :: String, [[c], [d]]) -> read (map (\x -> if x == c then d else x) (show v))
                _ -> case readMaybe b of
                  Just d -> v * 10 + d
                  Nothing -> error b
