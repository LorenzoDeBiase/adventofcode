import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.List (foldl')
import Data.Ord (Down(..))


--Parsing
numeri :: [String] -> [Int]
numeri = map read

parse :: String -> [String]
parse = lines

--Part 1

mappaOccorrenze:: Ord a => [a] -> Map.Map a Int
mappaOccorrenze = foldl' (\acc x -> Map.insertWith (+) x 1 acc) Map.empty

ordinamento:: Ord v => Map.Map k v -> [(k, v)]
ordinamento = sortOn (Down . snd) . Map.toList


part1 :: [Int] -> Int
part1 = product . map fst . take 3 . ordinamento . mappaOccorrenze

--Part 2

part2 :: [Int] -> Int
part2 = product . map fst . take 3 . reverse . ordinamento . mappaOccorrenze


-- Main
main :: IO ()
main = do
  raw <- readFile "input_01.txt"
  let dati = (numeri . parse) raw
  putStrLn $ "Parte 1: " ++ show (part1 dati)
  putStrLn $ "Parte 2: " ++ show (part2 dati)