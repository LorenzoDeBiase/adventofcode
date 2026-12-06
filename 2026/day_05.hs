import qualified Data.Set as Set
import Data.Char (digitToInt)
import Numeric (showOct)

-- Parsing:
pulisci :: Char -> Char
pulisci c
  | c `elem` ['[' , ']'] = ' '
  | otherwise = c

parse :: String -> [String]
parse = words . map pulisci


-- Part 1:
sostituisci:: Char -> Char -> String -> String
sostituisci a b stringa = map (\c -> if c==a then b else c) stringa

funzione :: Int -> String -> Int
funzione x [c]  = x*10 + digitToInt c
funzione x ('*': c : _)  = x * digitToInt c
funzione x ('/': c : _)  = div x  (digitToInt c)
funzione x (c: '-' : '>' : d: _)  = read (sostituisci c d (show x))
funzione x "oct" = read (showOct x "")
funzione x "bksp" = div x 10


rimuoviRipetizioni :: Ord a => [a] -> [a]
rimuoviRipetizioni = Set.toList . Set.fromList

part1:: [String] -> Int
part1 input = sum (rimuoviRipetizioni [foldl funzione 0 [x1, x2, x3 ]| x1 <-input,  x2 <-input, x3<- input])

-- Part 2:
funzione2 :: Int -> String -> Int
funzione2 x [c] 
    | length (show out) < 5 = out
    | otherwise = x
    where 
        out = x*10 + digitToInt c
funzione2 x ('*': c : _)  
    | length (show out) < 5 = out
    | otherwise = x
    where 
        out = x * digitToInt c
funzione2 x ('/': c : _) 
    | length (show out) < 5 = out
    | otherwise = x
    where 
        out  = div x  (digitToInt c)
funzione2 x (c: '-' : '>' : d: _) 
    | length (show out) < 5 = out
    | otherwise = x
    where 
        out  = read (sostituisci c d (show x))
funzione2 x "oct" 
        | length (show out) < 5 = out
    | otherwise = x
    where 
        out = read (showOct x "")
funzione2 x "bksp" 
    | length (show out) < 5 = out
    | otherwise = x
    where 
        out = div x 10

aggiungi :: [Int] -> Set.Set Int -> Set.Set Int
aggiungi xs s = Set.union s (Set.fromList xs)

part2 :: [String]  -> Set.Set Int -> [Int] -> Int
part2 dati insieme input= if any (`Set.notMember` insieme) output
                      then
                         part2 dati (aggiungi output insieme) (rimuoviRipetizioni output)
                      else
                         sum (Set.toList insieme)
                     where output= [funzione2 x istruzione | x <-input , istruzione <- dati]

-- Main
main :: IO ()
main = do
  raw <- readFile "input_05.txt"
  let dati = parse raw
  putStrLn $ "Parte 1: " ++ show (part1 dati)
  putStrLn $ "Parte 2: " ++ show (part2 dati (Set.singleton 0) [0])