import Data.List (foldl',  sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down(Down))

frequencies :: [String] -> [(String, Int)]
frequencies xs =
  Map.toList $ foldl' (\acc x -> Map.insertWith (+) x 1 acc) Map.empty xs

multiplyIds :: [(String, b)] -> Int
multiplyIds = product . map (read . fst)

part1 :: [(String,Int)] -> Int
part1 = multiplyIds . (take 3) . sortOn (Down . snd)

part2 :: [(String,Int)] -> Int
part2 = multiplyIds . (take 3) .  sortOn snd


main :: IO ()
main = do
      content <- frequencies . lines <$> (readFile "input.txt")
      putStr "Part1: \t"
      print . part1 $ content
      putStr "Part2: \t"
      print . part2 $ content
