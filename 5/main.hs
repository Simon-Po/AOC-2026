import Text.ParserCombinators.ReadP
import Data.Char (isDigit, digitToInt)
import Numeric (showOct)
import GHC.Internal.Show (intToDigit)
import Data.List (inits)
import GHC.Internal.Data.List
import qualified Data.Set as Set

data Instruction =
       SimpleAppend Int
     | Multiply Int
     | Divide Int
     | ReplaceAll Int Int
     | Oct
     | Backspace
     deriving (Eq,Ord,Show)

-- Parsing
digit = satisfy isDigit
simpleAppendParser =
                  SimpleAppend . digitToInt <$> (char '[' *>  digit <* char ']')
multiplyParser =
               Multiply . digitToInt <$> (char '[' *> char '*' *> digit <* char ']')
divideParser =
               Divide . digitToInt <$> (char '[' *> char '/' *> digit <* char ']')
digitInt = digitToInt <$> digit
replaceAllParser =
  between (char '[') (char ']') $
    ReplaceAll <$> digitInt <*> (string "->" *> digitInt)
octParser =
          Oct <$ string "[oct]"
backspaceParser =
                Backspace <$ string "[bksp]"
instructionParser = skipSpaces *> (choice [simpleAppendParser, multiplyParser, divideParser, replaceAllParser, octParser, backspaceParser]) <* skipSpaces
parse = readP_to_S (many instructionParser <* eof)




-- Simulation
possibleButtonpresses :: [Instruction] -> [[Instruction]]
possibleButtonpresses instructions = [[a,b,c] |a <- instructions, b <- instructions, c <-instructions]

runPressesPart1 :: [Instruction] -> Int
runPressesPart1 instructions =
           read $
           foldl executeInstruction "0" instructions
           where
           executeInstruction acc instruction =
                              case instruction of
                              SimpleAppend c -> acc ++ (show c)
                              Multiply c ->
                                       let current = read acc in
                                       show (current * c)
                              Divide c ->
                                       let current = read acc in
                                       show (current `div` c)
                              Backspace ->
                                    if length acc <= 1 then "0" else init acc

                              Oct -> showOct (read acc) ""

                              ReplaceAll from to ->
                                         map (\x -> if x == intToDigit from then intToDigit to else x) acc


runPressesPart2 :: [Instruction] -> Int
runPressesPart2 instructions =
  fromInteger (sum (explore [0] (Set.singleton 0)))
  where
    explore [] seen = seen
    explore (current : pending) seen =
      let nextDisplays = Set.fromList
            [ next
            | button <- instructions
            , let next = read (executeInstruction (show current) button) :: Integer
            , next <= 9999
            ]
          newDisplays = Set.difference nextDisplays seen
      in explore
           (Set.toList newDisplays ++ pending)
           (Set.union seen newDisplays)

    executeInstruction acc instruction =
      case instruction of
        SimpleAppend c ->
          if acc == "0" then show c else acc ++ show c
        Multiply c ->
          show (read acc * toInteger c)
        Divide c ->
          show (read acc `div` toInteger c)
        Backspace ->
          if length acc <= 1 then "0" else init acc
        Oct ->
          showOct (read acc :: Integer) ""
        ReplaceAll from to ->
          map (\x -> if x == intToDigit from then intToDigit to else x) acc

solve :: IO ()
solve = do
  input <- readFile "input.txt"
  case parse input of
    [(buttons, "")] -> do
      let presses = concatMap inits (possibleButtonpresses buttons)
      putStr "Part1: \t"
      print (sum (nub (map runPressesPart1 presses)))

      putStr "Part2: \t"
      print (runPressesPart2 buttons)
