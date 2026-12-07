module Main where

import Data.Char (isDigit, isNumber, isSpace)
import Data.List (find)
import Data.Map qualified as M
import Data.SBV
import Text.ParserCombinators.ReadP


--Parsing----------------------------------------------------------------------
data Instruction
  = DirectPosition String (Int, Int)
  | Offset String (Int, Int) String
  | Between String String String
  | ShovelPosition String String
  deriving (Show, Eq, Ord)

identifier :: ReadP String
identifier = munch1 (not . isSpace)

number :: ReadP Int
number = read <$> munch1 isDigit

signedNumber :: ReadP Int
signedNumber =
  (char '-' *> (negate <$> number))
    <++ (char '+' *> number)
    <++ number

coordinateParser :: ReadP (Int, Int)
coordinateParser =
  (,)
    <$> signedNumber
    <* char ','
    <*> signedNumber

directPositionParser =
  DirectPosition
    <$> identifier
    <* string " is at "
    <*> coordinateParser

offsetparser =
  Offset
    <$> identifier
    <* string " is "
    <*> coordinateParser
    <* string " from "
    <*> identifier

betweenparser =
  Between
    <$> identifier
    <* string " is between "
    <*> identifier
    <* string " and "
    <*> identifier

shovelparser =
  ShovelPosition
    <$> (string "SHOVEL is between " *> identifier)
    <* string " and "
    <*> identifier

parse = readP_to_S $ shovelparser <++ directPositionParser <++ offsetparser <++ betweenparser


--Part 1 ----------------------------------------------------------------------
-- Part 1 was solved with this first, now it is also solved with SBV
type KnownPositions = M.Map String (Int, Int)

buildKnownPositions :: [Instruction] -> KnownPositions
buildKnownPositions instructions =
  let m = M.empty
   in foldl
        ( \acc x -> case x of
            DirectPosition id (x, y) -> M.insert id (x, y) acc
            _ -> acc
        )
        M.empty
        instructions

resolve :: String -> [Instruction] -> KnownPositions -> (Int, Int)
resolve i instructions kp =
  case M.lookup i kp of
    Just pos -> pos
    Nothing ->
      case findInstruction i instructions of
        Just (DirectPosition _ pos) -> pos
        Just (Offset _ (offx, offy) dependency) ->
          let (depx, depy) = resolvePosition dependency
           in (depx + offx, depy + offy)
        Just (Between _ a b) ->
          midpoint a b
        Just (ShovelPosition a b) ->
          midpoint a b
        Nothing -> error ("Unknown position: " ++ i)
  where
    resolvePosition i = resolve i instructions kp
    midpoint a b =
      let (xa, ya) = resolvePosition a
          (xb, yb) = resolvePosition b
       in ((xa + xb) `div` 2, (ya + yb) `div` 2)

instructionId :: Instruction -> String
instructionId (DirectPosition i _) = i
instructionId (Offset i _ _) = i
instructionId (Between i _ _) = i
instructionId (ShovelPosition _ _) = "SHOVEL"

findInstruction :: String -> [Instruction] -> Maybe Instruction
findInstruction i = find ((== i) . instructionId)

getData = (map $ (\[(x, _)] -> x) . parse) . lines <$> readFile "input.txt"

-- Didnt work-------------------------------------------------------------------
-- Trying to solve part 2 by writing a constraint solver, it worked and got the
-- known connection from 113 to about 280 but not enough to find X
applyInstruction :: KnownPositions -> Instruction -> KnownPositions
applyInstruction kp (DirectPosition id (x, y)) = M.insert id (x, y) kp
applyInstruction kp (Offset id (x, y) dependency) =
  let resultA = M.lookup id kp
      resultB = M.lookup dependency kp
   in case (resultA, resultB) of
        -- both are already resolved nothing todo
        (Just _, Just _) -> kp
        (Just (xa, ya), Nothing) -> M.insert dependency ((xa - x), (ya - y)) kp
        (Nothing, Just (xb, yb)) -> M.insert id ((x + xb), (y + yb)) kp
        _ -> kp
applyInstruction kp (Between id a b) = getMidPoint kp id a b
applyInstruction kp (ShovelPosition a b) = getMidPoint kp "SHOVEL" a b

getMidPoint kp id a b =
  let id' = M.lookup id kp
      a' = M.lookup a kp
      b' = M.lookup b kp
   in case (id', a', b') of
        (Just _, Just _, Just _) -> kp
        (Nothing, Just (x1, y1), Just (x2, y2)) -> M.insert id ((x1 + x2) `div` 2, (y1 + y2) `div` 2) kp
        (Just (idx, idy), Just (ax, ay), Nothing) -> M.insert b (2 * idx - ax, 2 * idy - ay) kp
        (Just (idx, idy), Nothing, Just (bx, by)) -> M.insert a ((2 * idx - bx), (2 * idy - by)) kp
        _ -> kp

runConstraintSolving instructions =
  until (\(old, current) -> old == current) (\(_, current) -> (current, apply current)) (M.empty, apply M.empty)
  where
    apply c = foldl applyInstruction c instructions

-- Part 2 --------------------------------------------------------------------
-- Since the self-made one failed and i am really not up for implementing Gaussian elimination
-- myself i will use sbv never used that before either so atleast i am learning something.

type SymbolicPosition = (SReal, SReal)

type SymbolMap = M.Map String SymbolicPosition

applyConstraint :: SymbolMap -> Instruction -> Symbolic ()
applyConstraint _m (DirectPosition _ _) = pure ()
applyConstraint m (Offset ident (x,y) dependency) = do
                let (sx, sy) = m M.! ident
                    (dx, dy) = m M.! dependency
                    lx = literal (fromIntegral x)
                    ly = literal (fromIntegral y)
                constrain $ (dx + lx) .== sx
                constrain $ (dy + ly) .== sy
-- I can use M.! even if it would throw an exeption,
-- the building of the map guarantees that every ident has a member
applyConstraint m (Between ident a b) = do
  let (sx, sy) = m M.! ident
      (ax, ay) = m M.! a
      (bx, by) = m M.! b
  constrain $ (2 * sx) .== (ax + bx)
  constrain $ (2 * sy) .== (ay + by)

applyConstraint m (ShovelPosition a b) = do
  let (sx, sy) = m M.! "SHOVEL"
      (ax, ay) = m M.! a
      (bx, by) = m M.! b
  constrain $ (2 * sx) .== (ax + bx)
  constrain $ (2 * sy) .== (ay + by)


createEmptyEntry :: String -> SymbolMap -> Symbolic SymbolMap
createEmptyEntry ident m =
  case M.lookup ident m of
    Just _ -> pure m
    Nothing -> do
      sx <- sReal ("x" ++ ident)
      sy <- sReal ("y" ++ ident)
      pure (M.insert ident (sx, sy) m)

createSymbolicMap :: [Instruction] -> SymbolMap -> Symbolic SymbolMap
createSymbolicMap [] m = pure m
createSymbolicMap ((Offset ident1 _ ident2) : rest) m =
  createEmptyEntry ident1 m
    >>= createEmptyEntry ident2
    >>= createSymbolicMap rest
createSymbolicMap ((Between ident1 ident2 ident3) : rest) m =
  createEmptyEntry ident1 m
    >>= createEmptyEntry ident2
    >>= createEmptyEntry ident3
    >>= createSymbolicMap rest
createSymbolicMap ((ShovelPosition ident1 ident2) : rest) m =
  createEmptyEntry ident1 m
    >>= createEmptyEntry ident2
    >>= createEmptyEntry "SHOVEL"
    >>= createSymbolicMap rest
createSymbolicMap ((DirectPosition ident (x,y)) : rest) m = do
  m' <- createEmptyEntry ident m
  let (sx, sy) = m' M.! ident
  constrain $ sx .== literal (fromIntegral x)
  constrain $ sy .== literal (fromIntegral y)
  createSymbolicMap rest m'

solveSymbolic :: [Instruction] -> IO SatResult
solveSymbolic instructions = sat $ do
  m <- createSymbolicMap instructions M.empty
  -- I dont have to use foldM here, we do not need to update the map all we do here
  -- is modify the Symbolic context
  mapM_ (applyConstraint m) instructions


main :: IO ()
main = do
  inst <- getData
  result <- solveSymbolic inst

  putStrLn $ "Part1: \t" ++ getPosition result "SHOVEL"
  putStrLn $ "Part2: \t" ++ getPosition result "X"

getPosition :: SatResult -> String -> String
getPosition res ident =
  case (getModelValue ("x" ++ ident) res :: Maybe AlgReal,
        getModelValue ("y" ++ ident) res :: Maybe AlgReal) of
    (Just x, Just y) -> show x ++ "," ++ show y
    _                -> "Unresolved"
