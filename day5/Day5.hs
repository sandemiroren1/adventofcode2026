module Day5 where

import Data.Char
import Data.List
import Data.Set (Set)
import Data.Set qualified as Set

data Operation = Octal | Replace Int Int | Divide Int | Multiply Int | Append Int | Id
  deriving (Show)

replace :: String -> (Char, Char) -> String
replace [] _ = []
replace (x : xs) (a, b) | x == a = b : replace xs (a, b) | otherwise = x : replace xs (a, b)

parseWord :: String -> Operation
parseWord ('[' : a : '-' : '>' : b : "]") = Replace (digitToInt a) (digitToInt b)
parseWord "[bksp]" = Divide 10
parseWord "[oct]" = Octal
parseWord ('[' : '/' : a : "]") = Divide $ digitToInt a
parseWord ('[' : '*' : a : "]") = Multiply $ digitToInt a
parseWord ('[' : a : "]") = Append $ digitToInt a

decimalToOctal :: Int -> Int
decimalToOctal 0 = 0
decimalToOctal x = 10 * decimalToOctal (x `div` 8) + (x `mod` 8)

doOperation :: Operation -> Int -> Int
doOperation (Replace a b) c = read $ replace (show c) (chr (ord '0' + a), chr (ord '0' + b))
doOperation (Divide a) b = b `div` a
doOperation (Multiply a) b = b * a
doOperation (Append a) b = b * 10 + a
doOperation Octal b = decimalToOctal b
doOperation Id b = b

part1 :: [Operation] -> Int
part1 ops = sum $ nub [doOperation c $ doOperation b $ doOperation a 0 | a <- ops', b <- ops', c <- ops']
 where
  ops' = Id : ops

bruteForce :: [Int] -> [Operation] -> [Int] -> [Int]
bruteForce [] _ _ = []
bruteForce nums operations oldNums = newOldNums ++ bruteForce newNumbers operations newOldNums
 where
  asSet = Set.fromList oldNums
  newNumbers = Set.toList $ Set.fromList $ filter (`notElem` asSet) $ filter (<= 9999) [doOperation a b | a <- operations, b <- nums]
  newOldNums = Set.toList $ Set.fromList $ newNumbers ++ oldNums

part2 :: [Operation] -> Int
part2 ops = sum $ nub $ bruteForce [0] ops []
main = do
  x <- readFile "input"
  let y = map parseWord $ words $ concat $ lines x
  print $ part2 y
