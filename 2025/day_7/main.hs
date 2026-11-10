import Data.Array

-- sample :: String
-- sample = unlines 
--     [ ".......S......."
--     , "..............."
--     , ".......^......."
--     , "..............."
--     , "......^.^......"
--     , "..............."
--     , ".....^.^.^....."
--     , "..............."
--     , "....^.^...^...."
--     , "..............."
--     , "...^.^...^.^..."
--     , "..............."
--     , "..^...^.....^.."
--     , "..............."
--     , ".^.^.^.^.^...^."
--     , "..............."
--     ]

type Pos = (Int, Int)

-- [Note] Idiomatically, we should be separating the input grid, and the state of the simulation, here the two are amalgamated
data Cell = Normal Int 
          | Splitter Int
          deriving (Show, Eq)

beam :: Cell -> Int
beam  (Normal n)   = n
beam  (Splitter _) = 0

isSplitter :: Cell -> Bool
isSplitter (Splitter _) = True
isSplitter _            = False

at :: Grid -> Pos -> Cell
at g p
  | inRange (bounds g) p = g ! p
  | otherwise            = Normal 0

type Grid = Array Pos Cell

data GridState = GridState {
    grid :: Grid,
    splits :: Int
}

parse :: String -> Grid
parse str = let
    xs = lines str
    dim = (length xs, length $ head xs)
    cell '.' = Normal 0
    cell 'S' = Normal 1
    cell '^' = Splitter 0
    cell c   = error ("unexpected character " ++ show c)
    cells = do
        (row, line) <- zip [1..] xs
        (col, char) <- zip [1..] line
        pure $ ((row, col), cell char)
    in array ((1,1), dim) cells

tick :: GridState -> Int -> GridState
tick st@GridState{grid, splits} row =
  st { grid = grid // newRow, splits = splits + hits }
  where
    (_, (_, cols)) = bounds grid
    above c = beam (grid `at` (row - 1, c))
    into c
      | isSplitter (grid `at` (row, c)) = above c
      | otherwise = 0
    newRow = do
      col <- [1 .. cols]
      let cell = case grid ! (row, col) of
            Normal _   -> Normal (above col + into (col - 1) + into (col + 1))
            Splitter _ -> Splitter (above col)
      pure ((row, col), cell)
    hits = length [() | (_, Splitter n) <- newRow, n > 0]


run :: Grid -> GridState
run grid = foldl' tick (GridState grid 0) [2..rows]
    where (_, (rows, _)) = bounds grid

timelines :: GridState -> Int
timelines GridState{grid} = 
    sum [beam cell | ((r, _), cell) <- assocs grid, r == rows]
    where (_, (rows, _)) = bounds grid
    
main :: IO ()
main = do
    -- let parsed = parse sample
    parsed <- parse <$> readFile "./input.txt"
    let final = run parsed
    putStrLn $ "Part one: " ++ (show $ splits final)
    putStrLn $ "Part two: " ++ (show $ timelines final)
