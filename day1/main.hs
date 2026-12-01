import Data.List
import Data.Set (Set)
import Data.Set qualified as Set

part1 :: [Int] -> Int
part1 nums
  | length unique > 3 = part1 $ nums \\ unique
  | otherwise = product unique
 where
  unique = Set.toList $ Set.fromList nums

part2 nums = part2Help nums []

part2Help :: [Int] -> [Int] -> Int
part2Help nums missing
  | length missing == 3 = product missing
  | otherwise = part2Help stripped newlyRemoved
 where
  unique = Set.toList $ Set.fromList nums
  stripped = nums \\ unique
  newlyRemoved = missing ++ filter (not . flip elem stripped) nums

main = do
  x <- readFile "input"
  let y = map read $ lines x
  let z = show $ part2 y
  putStrLn z
