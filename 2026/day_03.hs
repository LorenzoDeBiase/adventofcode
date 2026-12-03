
-- Parsing:
type Coord = (Int, Int)

coordinate:: [String] -> [Coord]
coordinate righe = [(x,y) | (x, riga) <- zip [0..] righe, (y, carattere) <- zip [0..] riga, carattere=='#']



parse :: String -> [Coord]
parse = coordinate . lines

-- Part 1:

part1 :: [Coord] -> Int
part1 input  = length [((x1,y1),(x2,y2),(x3,y3),(x4,y4))| (x1,y1)<- input, (x2,y2)<- input, x2>x1, y2==y1, (x3,y3)<- input, y3>y1, x3==x1, y3-y1==x2-x1, (x4,y4)<- input, x4==x2, y4==y3]


--Part 2:

part2 :: [Coord] -> Int
part2 input  = length [((x1,y1),(x2,y2),(x3,y3),(x4,y4))| (x1,y1)<- input, (x2,y2)<- input, x2>x1, y2>=y1, (x3,y3)<- input, y3>y1, x3==x1+(y1-y2), y3-y1==x2-x1, (x4,y4)<- input, x4==x2+(y1-y2), y4==y3+(y2-y1)]

-- Main:

main :: IO ()
main = do
  raw <- readFile "input_03.txt"
  let dati = parse raw
  putStrLn $ "Parte 1: " ++ show (part1 dati)
  putStrLn $ "Parte 2: " ++ show (part2 dati)