import Data.List
import Data.Set (Set)
import Data.Set qualified as Set

type Point = (Int, Int)

isAllPresent :: [Point] -> [Point] -> Bool
isAllPresent points = all (`elem` points)

makeSquare :: Point -> Point -> [Point]
makeSquare a@(x1, y1) b@(x2, y2) = [a, b, (x1 - dy, y1 + dx), (x2 - dy, y2 + dx)]
 where
  dx = x1 - x2
  dy = y1 - y2

part1 :: [Point] -> Int
part1 points = sum [1 | point@(x, y) <- points, squareSize <- [1 .. 200], isAllPresent points (makeSquare point (x + squareSize, y))]

part2 :: [Point] -> Int
part2 points = sum [1 | a@(x1, y1) <- points, b@(x2, y2) <- points, a /= b, isAllPresent points $ makeSquare a b] `div` 4

main = do
  x <- readFile "input"
  let y = lines x
  let z = concat [[(x, y) | (y, c) <- zip [0 ..] line, c == '#'] | (x, line) <- zip [0 ..] y]
  print $ part2 z
