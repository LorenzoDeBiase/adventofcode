

-- Parsing:
parse :: String -> [[String]]
parse input = map  (drop 2 . words) (lines input)


-- Part 1:
decodificaInput:: [String] -> Int -> Int
decodificaInput ["acc", "+" , x] acc = acc + (read x)
decodificaInput [x, "-" , "acc"] acc = (read x) - acc
decodificaInput [x,"-","acc","if","acc",">",y] acc = if acc > (read y) then (read x) - acc else acc
decodificaInput [x,"-","acc","if","acc","<",y] acc = if acc < (read y) then (read x) - acc else acc
decodificaInput ["acc","+",x,"if","acc",">",y] acc = if acc > (read y) then acc + (read x) else acc
decodificaInput ["acc","+",x,"if","acc","<",y] acc = if acc < (read y) then acc + (read x) else acc



part1 :: [[String]] -> Int -> Int
part1 [] numero = numero
part1 (x:xs) numero = part1 xs (decodificaInput x numero)

-- Part 2:
part2 :: [String] -> Int
part2 _ = 0

-- Main
main :: IO ()
main = do
  raw <- readFile "input_11.txt"
  let dati = parse raw
  putStrLn $ "Parte 1: " ++ show (part1 dati 2026)
  --putStrLn $ "Parte 2: " ++ show (part2 dati)
