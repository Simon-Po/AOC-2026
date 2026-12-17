import Data.Char (isSpace)
import Data.List (delete, maximumBy)
import Data.Ord (comparing)

data State = Red | Orange | Yellow | Green | Blue | Violet
     deriving (Eq, Ord, Show, Enum, Bounded)


getDistance :: State -> State -> Int
getDistance begin end = 1 + length (takeWhile (/= end) (drop 1 fromBegin))
  where
    fromBegin = dropWhile (/= begin) colors
    colors = cycle [minBound..maxBound]


makeInstructions :: String -> [State]
makeInstructions = map match
                 where
                 match 'r' = Red
                 match 'o' = Orange
                 match 'y' = Yellow
                 match 'g' = Green
                 match 'b' = Blue
                 match 'v' = Violet

runRobot :: [State] -> State  -> Int
runRobot [] _ = 0
runRobot (instruction : rest) state = distance + runRobot rest instruction
                      where
                      distance = getDistance state instruction

sortByBiggestJump :: [State] -> [State]
sortByBiggestJump [] = []
sortByBiggestJump states = go Red (delete Red states)
  where
    go current [] = [current]
    go current remaining =
      let next = maximumBy (comparing (getDistance current)) remaining
      in current : go next (delete next remaining)

solve :: IO ()
solve = do
      content <- makeInstructions . filter (not . isSpace) <$> readFile "input.txt"
      putStr "Part1: \t"
      print (runRobot content Red)
      putStr "Part2: \t"
      print (runRobot (sortByBiggestJump content) Red)
