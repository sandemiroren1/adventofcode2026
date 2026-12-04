import Control.Monad
import Data.List
import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as Set

equalC :: Char -> Char -> (Char, Char)
equalC '?' a = (a, a)
equalC a '?' = (a, a)
equalC a b = (a, b)

solve :: String -> String -> Bool
solve "" _ = True
solve word prefix
  | isPrefix = solve (drop (length prefix) word) newPrefix
  | otherwise = False
 where
  equalisedPrefix = zipWith equalC word prefix
  isPrefix = all (uncurry (==)) equalisedPrefix
  newPrefix = map fst equalisedPrefix

part1 :: [String] -> Int
part1 words = b + length words
 where
  Just b = foldM (fmap . (+)) 0 $ map (\word -> findIndex (solve word) $ prefixes word) words
  prefixes = drop 1 . inits

part2 :: [String] -> Int
part2 words = part1 [concat words]

main = do
  x <- readFile "input"
  let y = lines x
  print $ part2 y
