import Data.Char (isSpace)
import Data.List (sort, tails)
import qualified Data.Set as Set

-- building a list of every possible substring that could be a square
-- Big O of n^5 btw incredibly slow
part1 :: String -> [String]
part1 s =
  [ square
  | side <- [2 .. width]
  , row <- [0 .. width - side]
  , col <- [0 .. width - side]
  , let square =
          concat
            [ take side (drop (r * width + col) s)
             Big O of n^5 btw incredibly slow
            | r <- [row .. row + side - 1]
            ]
  , isSquare square
  ]
  where
    width = floor (sqrt (fromIntegral (length s) :: Double))
    isSquare s = ((s !! 0) == '#')
            && ((s !! ((length s)-1)) == '#')
            && ((s !! (sideLength - 1)) == '#')
            && ((s !! ((length s)- sideLength)) == '#')
         where
         sideLength = floor $ sqrt $ (fromIntegral $ length s)

-- coordinates, math, eww
part2 :: String -> [[(Int, Int)]]
part2 s =
  Set.toList . Set.fromList $
    [ sort [p, q, r, t]
    | (p:rest) <- tails points
    , q <- rest
    , sign <- [-1, 1]
    , let (dx, dy) = (fst q - fst p, snd q - snd p)
    , let (px, py) = (sign * (-dy), sign * dx)
    , let r = (fst p + px, snd p + py)
    , let t = (fst q + px, snd q + py)
    , Set.member r pointSet
    , Set.member t pointSet
    ]
  where
    width = floor (sqrt (fromIntegral (length s) :: Double))
    points =
      [ (i `mod` width, i `div` width)
      | (i, c) <- zip [0..] s
      , c == '#'
      ]
    pointSet = Set.fromList points

solve :: IO ()
solve = do
      content <- filter (not . isSpace) <$> readFile "test.txt"
      putStr "Part1: \t"
      print $ length $ part1 content
      putStr "Part2: \t"
      print $ length $ part2 content
