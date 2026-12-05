import Data.List (find)

solution :: String -> Maybe Int
solution s =
  find works [1 .. length s]
  where
    works k =
      all (sameColor . slotChars k) [0 .. k - 1]

    slotChars k slot =
      [ c
      | (i, c) <- zip [0 ..] s
      , i `mod` k == slot
      , c /= '?'
      ]

    sameColor []     = True
    sameColor (c:cs) = all (== c) cs

solve :: IO ()
solve = do
  content <- lines <$> readFile "input.txt"
  putStr "Part1: \t"
  print . sum $ map (maybe 0 id . solution) content

  putStr "Part2: \t"
  print $ case solution (concat content) of
        Just k  -> k
        Nothing -> -1
