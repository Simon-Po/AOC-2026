module Main where

import Data.Char (isDigit)
import Text.ParserCombinators.ReadP

field :: String -> ReadP a -> ReadP a
field name parser =
  string (name ++ ": ") *> parser <* skipSpaces

integer :: ReadP Integer
integer = read <$> munch1 isDigit

parseInput :: ReadP (String, Integer, Integer)
parseInput =
  (,,)
    <$> field "Seed" (munch1 (/= '\n'))
    <*> field "Password start" integer
    <*> field "Password length" integer

parse :: String -> (String, Integer, Integer)
parse input =
  case readP_to_S (parseInput <* eof) input of
    [(result, "")] -> result
    _ -> error "Invalid input"

lengthAt :: Integer -> Integer -> Integer
lengthAt seedLength n =
  seedLength + (n * (n + 1)) `div` 2

findStep :: Integer -> Integer -> Integer
findStep seedLength idx = search 0 (idx + 1)
  where
    search lo hi
      | lo >= hi = lo
      | lengthAt seedLength mid > idx = search lo mid
      | otherwise = search (mid + 1) hi
      where
        mid = (lo + hi) `div` 2

originalIndex :: Integer -> Integer -> Integer -> Integer
originalIndex seedLength n idx =
  sourceEnd - offset
  where
    sourceEnd = 2 * n - 2
    blockStart = lengthAt seedLength (n - 1)
    offset = idx - blockStart

charAt :: String -> Integer -> Char
charAt seed idx
  | idx < seedLength = seed !! fromIntegral idx
  | otherwise =
      let n = findStep seedLength idx
          idx' = originalIndex seedLength n idx
       in charAt seed idx'
  where
    seedLength = fromIntegral (length seed)

password :: String -> Integer -> Integer -> String
password seed start len =
  map (charAt seed) [start - 1 .. start + len - 2]

main :: IO ()
main = do
  (seed, passwordStart, passwordLength) <-
    parse <$> readFile "input.txt"

  let part1 = password seed passwordStart passwordLength
      part2 = password seed
                (passwordStart + 100000000000000)
                passwordLength

  putStrLn $ "Part1: " ++ part1
  putStrLn $ "Part2: " ++ part2
