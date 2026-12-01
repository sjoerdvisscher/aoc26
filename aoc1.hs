import Data.List (sortOn)
import Data.Map qualified as M
import Data.Ord (Down (..))

main :: IO ()
main =
  interact
    ( show
        . product
        . take 3
        . map fst
        . sortOn (Down . snd)
        . M.toList
        . M.fromListWith (+)
        . map ((,1 :: Int) . read @Int)
        . lines
    )
