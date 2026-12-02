import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.List (sort, group, transpose,zip)
import Data.Char (isDigit, digitToInt)

-- Parsing:
parse :: String -> [String]
parse = words


-- Part 1:
listaCoppie :: [a] -> [(a,a)]
listaCoppie xs = zip xs (drop 1 xs)


distanzaRobot:: (Int, Int) -> Int
distanzaRobot (a,b)
              | a < b = b-a
              | otherwise = 6 - (a-b)

daCharAPosizione :: Char -> Int
daCharAPosizione a
              | a == 'r' = 1
              | a == 'o' = 2
              | a == 'y' = 3
              | a == 'g' = 4
              | a == 'b' = 5
              | a == 'v' = 6

part1 :: [String] -> Int
part1 input = sum [distanzaRobot(daCharAPosizione(a),daCharAPosizione(b))| (a,b) <- listaCoppie ("r" ++ (head input)) ]


-- Part 2:

contaOccorrenze:: Eq a => a -> [a] -> Int
contaOccorrenze y xs = length [x | x <-xs, x==y]
 
modificaInput:: [String]-> [String]
modificaInput input = [ replicate (contaOccorrenze 'r' (head input)) 'r' ++ replicate (contaOccorrenze 'v' (head input)) 'v' ++ replicate (contaOccorrenze 'b' (head input)) 'b' ++ replicate (contaOccorrenze 'g' (head input)) 'g' ++ replicate (contaOccorrenze 'y' (head input)) 'y' ++ replicate (contaOccorrenze 'o' (head input)) 'o']


part2 :: [String] -> Int
part2  = part1 . modificaInput

-- Main
main :: IO ()
main = do
  raw <- readFile "input_02.txt"
  let dati = parse raw
  putStrLn $ "Parte 1: " ++ show (part1 dati)
  putStrLn $ "Parte 2: " ++ show (part2 dati)
