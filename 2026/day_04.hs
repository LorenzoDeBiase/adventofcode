import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.List (sort, group, transpose)
import Data.Char (isDigit, digitToInt)
import Language.Haskell.TH (Strict)

-- Parsing 
parse :: String -> [String]
parse = lines

-- Part 1:
isValid:: String -> String -> Bool
isValid xs ys = length [ x | (x,y) <- zip xs ys, x == y || y == '?' ] == length ys


replica:: String -> String -> String
replica xs ys = concat (replicate k xs) where k = 1 + div (length ys) (length xs) 


specializza:: String -> String -> String
specializza xs ys = ""     -- specializziamo i '?' dal loro primo rappresentante per tutti quelli dopo nella stessa classe di resto

lunghezzaGeneratoriMinimi:: String -> [String]
lunghezzaGeneratoriMinimi xs = [(take i xs) | i <- [1 .. length xs], isValid (replica (take i xs) xs) xs ]

part1 :: [String] -> Int
part1 input = length input

part2 :: [String] -> Int
part2 _ = 0

main :: IO ()
main = do
  raw <- readFile "input_04.txt"
  let dati = parse raw
  print(replica "o??v??" "o??v???y")
  print(zip "o??v??o??v??" "o??v???y")
  print( isValid "o?o?o?o?o?" "o??v???y")
  print(lunghezzaGeneratoriMinimi "o??v???y")
  putStrLn $ "Parte 1: " ++ show (part1 dati)
  putStrLn $ "Parte 2: " ++ show (part2 dati)
