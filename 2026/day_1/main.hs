import Data.HashMap.Strict (HashMap, empty, insertWith, toList)
import Data.List (sortBy)
import Data.Ord (comparing, Down (Down))

parse :: String -> [Int]
parse str = read <$> lines str

buildMap :: [Int] -> HashMap Int Int
buildMap = foldl' step empty 
    where step m x = insertWith (+) x 1 m

-- sortBy: https://ro-che.info/articles/2016-04-02-descending-sort-haskell
topThree :: [(Int, Int)] -> (Int, Int) -> [(Int, Int)]
topThree xs e = take 3 $ sortBy (comparing $ Down . snd) (e:xs)

bottomThree :: [(Int, Int)] -> (Int, Int) -> [(Int, Int)]
bottomThree xs e = take 3 $ sortBy (comparing snd) (e:xs)

solveWith :: ([(Int, Int)] -> (Int, Int) -> [(Int, Int)]) -> [Int] -> Int
solveWith f xs = foldl' (*) 1 (fst <$> top)
    where m = buildMap xs
          top = foldl' f [] (toList m)

main :: IO ()
main = do
    input <- parse <$> readFile "./input.txt"
    putStrLn $ "Part One: " <> show (solveWith topThree input)
    putStrLn $ "Part Two: " <> show (solveWith bottomThree input)
