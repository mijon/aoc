import Data.List
import Data.Ord (comparing)

parseInput :: String -> [Int]
parseInput = map read . lines
  
countOccurences :: Ord a => [a] -> [Int]
countOccurences ns = map length $ group $ sort ns

-- This applicative use here is equivalent to LiftA2 from Control.Applicative,
-- and also equal to the S' combinator
countGroups :: Ord a => [a] -> [(a, Int)]
countGroups = zip <$> (nub . sort) <*> countOccurences

part f = product . map fst . take 3 . f . sortBy (comparing snd) . countGroups
part1 = part reverse
part2 = part id

main :: IO ()
main = do
  input <- parseInput <$> readFile "../input/01_input.txt"
  print $ part1 input
  print $ part2 input
