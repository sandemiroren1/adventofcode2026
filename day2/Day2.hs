import Data.List
import Data.Set (Set)
import Data.Set qualified as Set

waypoints :: String
waypoints = cycle "roygbv"

part1 :: String -> Int
part1 chars = length $ part1Help chars $ drop 1 waypoints

part1Help :: String -> String -> String
part1Help [] start = ""
part1Help (x : y) points = walked ++ x : part1Help y rest
 where
  (walked, _ : rest) = break (== x) points

goatedOrder = "rvbgyo"

part2 :: [Char] -> Int
part2 = part1 . sortOn (`elemIndex` goatedOrder)

main = do
  x <- readFile "input"
  let y = concat $ lines x
  print $ part2 y
