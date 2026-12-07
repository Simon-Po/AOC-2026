import Text.ParserCombinators.ReadP
import Data.Char (isDigit)
import System.Process (readProcess)
import qualified Data.Map.Strict as M

data Connection = Connection Int [Int]
  deriving (Show, Eq, Ord)

parse :: String -> Connection
parse x = fst $ head (readP_to_S parser x)
  where
    number = read <$> munch1 isDigit

    parser =
      Connection <$> number
        <* char '-'
        <*> sepBy1 number (char ',')
        <* eof

toDot :: [Connection] -> String
toDot cs = unlines $
  ["strict graph {"]
  ++ [show a ++ " -- " ++ show b ++ ";"
     | Connection a bs <- cs, b <- bs]
  ++ ["}"]

type Point = (Double, Double)

sub (x,y) (a,b) = (x-a, y-b)
add (x,y) (a,b) = (x+a, y+b)
scale s (x,y) = (s*x, s*y)
cross (x,y) (a,b) = x*b - y*a

transform :: [Point] -> [Point] -> Point -> Point
transform [a,b,c] [a',b',c'] p =
  a' `add` scale u (sub b' a')
     `add` scale v (sub c' a')
  where
    ab = sub b a
    ac = sub c a
    ap = sub p a

    u = cross ap ac / cross ab ac
    v = cross ab ap / cross ab ac

solve :: IO ()
solve = do
  inp <- map parse . lines <$> readFile "input.txt"

  output <- readProcess "neato" ["-Tplain"] (toDot inp)

  let pos = M.fromList
        [(read i :: Int, (read x, read y))
        | ("node":i:x:y:_) <- map words (lines output)]

      source = map (pos M.!) [1,2,3]
      target = [(47,30), (29,59), (56,35)]

      (x,y) = transform source target (pos M.! 2026)

  print (round x, round y)
