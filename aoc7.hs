import Control.Monad (forM_)
import Data.List.Split (splitOn)
import Data.SBV (SReal, Symbolic, constrain, runSMT, uninterpret, (.==))
import Data.SBV.Control (checkSat, getValue, query)
import Linear.V2 (V2 (V2))

main :: IO ()
main = getContents >>= solve >>= putStrLn

solve :: String -> IO String
solve input = runSMT $ do
  forM_ (lines input) parse
  query $ do
    _ <- checkSat
    let coordinates (V2 x y) = (,) <$> getValue x <*> getValue y
    show <$> ((,) <$> coordinates (pos "SHOVEL") <*> coordinates (pos "X"))

pos :: String -> V2 SReal
pos name = V2 (uninterpret (name ++ "_x")) (uninterpret (name ++ "_y"))

parse :: String -> Symbolic ()
parse line = case words line of
  [name, "is", "at", point] -> pos name `eq` parsePoint point
  [name, "is", offset, "from", origin] -> pos name `eq` (pos origin + parsePoint offset)
  [name, "is", "between", first, "and", second] -> (2 * pos name) `eq` (pos first + pos second)
  _ -> error ("Unknown instruction: " ++ line)
 where
  eq a b = forM_ (liftA2 (.==) a b) constrain

parsePoint :: String -> V2 SReal
parsePoint point = case splitOn "," point of
  [x, y] -> V2 (fromIntegral $ rd x) (fromIntegral $ rd y)
  _ -> error ("Invalid coordinates: " ++ point)
 where
  rd ('+' : s) = read s :: Int
  rd s = read s
