import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.List (find)
import Data.Char (isDigit, digitToInt)
import Debug.Trace (trace)

-- Parsing 
parse :: String -> [String]
parse = lines

-- Part 1:
isValid:: String -> String -> Bool
isValid xs ys = length [ x | (x,y) <- zip xs ys, x == y || x == '?' || y== '?' ] == length ys


replica:: String -> String -> String
replica xs ys = concat (replicate k xs) where k = 1 + div (length ys) (length xs) 

caratteriModulo:: Int -> Int -> String -> [Char]
caratteriModulo k n stringa = [x | (x,y) <- zip stringa [0..], y `mod` n == k] 

primoCarattere:: [Char] -> Char
primoCarattere ['?'] = '?'
primoCarattere (x:xs) = if x=='?'  then primoCarattere xs  else x

specializza:: String -> String -> String
specializza [x] ys = [primoCarattere ys]
specializza xs ys = [ if x /='?' then x else primoCarattere (caratteriModulo i (length xs) ys)  | (x,i)  <- zip xs [0..(length xs)]]

lunghezzaGeneratoriMinimi:: String -> Int
lunghezzaGeneratoriMinimi xs = minimum [ i | i <- [1 .. length xs], isValid (replica (specializza (take i xs) xs) xs) xs ]

part1 :: [String] -> Int
part1 input = sum [lunghezzaGeneratoriMinimi x| x <- input]

--Part 2

part2 :: String -> Maybe  Int
part2 xs =  find (\i ->  trace ("provo i = " ++ show i) $ isValid (replica (specializza (take i xs) xs) xs) xs )  [1 .. length xs]


main :: IO ()
main = do
  raw <- readFile "input_04.txt"
  let dati = parse raw
  print(length (concat dati))
  putStrLn $ "Parte 1: " ++ show (part1 dati)
  putStrLn $ "Parte 2: " ++ show (part2 (concat dati))