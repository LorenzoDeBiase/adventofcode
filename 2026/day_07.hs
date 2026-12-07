import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Char (isDigit, digitToInt)
import Data.Maybe (mapMaybe)
import qualified Data.Map.Strict as Map
import Control.Applicative ((<|>))


-- Parsing:
type Coord=(Int,Int)

parse :: String -> [[String]]
parse input = map parseRiga (map words  (lines input))

parseRiga::[String] -> [String]
parseRiga [nome, "is", "at", xy] = ["A", nome, xy]
parseRiga [nome, "is","between",x,"and",y] = ["B" , nome, x, y]
parseRiga [nome,"is",xy,"from",rif]=["C", nome, xy, rif]

-- Part 1:

leggiInt:: String -> Int
leggiInt ('+':x) = read x
leggiInt x = read x


leggiCoppia:: String -> (Int, Int)
leggiCoppia stringa = let (a , b) = break (== ',') stringa in (leggiInt a, leggiInt (drop 1 b) )


eseguiComando:: Map.Map String (Int,Int) -> [String] -> Maybe ((String),(Int, Int))
eseguiComando _ ["A", nome, xy]= Just  (nome, leggiCoppia xy)
eseguiComando dizionario ["B", nome, rif1, rif2] = do
    (x1, y1) <- Map.lookup rif1 dizionario 
    (x2, y2) <- Map.lookup rif2 dizionario
    Just (nome , ((x1 + x2) `div` 2, (y1 + y2) `div` 2) )
eseguiComando dizionario ["C" , nome, xy, rif] = do 
    (x,y) <- Map.lookup rif dizionario
    let (dx, dy) = leggiCoppia xy
    Just (nome, (x+dx, y+dy))


eseguiTutto:: Map.Map String (Int,Int) -> [[String]] -> Map.Map String (Int, Int)
eseguiTutto dizionario input =
    let trovati  = mapMaybe (eseguiComando dizionario) input 
        dizionarioNuovi = Map.difference (Map.fromList trovati) dizionario
        nuovoDizionario = Map.union dizionario dizionarioNuovi
    in if Map.member "SHOVEL" nuovoDizionario
        then nuovoDizionario
        else eseguiTutto nuovoDizionario input



part1 :: [[String]] -> Maybe (Int,Int)
part1 input =
    let dizionarioFinale = eseguiTutto Map.empty input
    in Map.lookup "SHOVEL" dizionarioFinale 


-- Part 2:
eseguiComando2:: Map.Map String (Int,Int) -> [String] -> Maybe ((String),(Int, Int))
eseguiComando2 _ ["A", nome, xy]= Just  (nome, leggiCoppia xy)
eseguiComando2 dizionario ["B", nome, rif1, rif2] =
    caso1 <|> caso2 <|> caso3
    where 
        caso1 = do
          (x1, y1) <- Map.lookup rif1 dizionario 
          (x2, y2) <- Map.lookup rif2 dizionario
          Just (nome , ((x1 + x2) `div` 2, (y1 + y2) `div` 2) )
        caso2 = do
          (p, q) <- Map.lookup nome dizionario 
          (x2, y2) <- Map.lookup rif2 dizionario
          Just (rif1 , (2*p - x2, 2*q - y2 ))
        caso3 = do
          (x1, y1) <- Map.lookup rif1 dizionario 
          (p, q) <- Map.lookup nome dizionario
          Just (rif2 , (2*p - x1, 2*q - y1 ))

eseguiComando2 dizionario ["C" , nome, xy, rif] = do 
      (x,y) <- Map.lookup rif dizionario
      let (dx, dy) = leggiCoppia xy
      Just (nome, (x+dx, y+dy))


eseguiTutto2:: Map.Map String (Int,Int) -> [[String]] -> Map.Map String (Int, Int)
eseguiTutto2 dizionario input =
    let trovati  = mapMaybe (eseguiComando2 dizionario) input 
        dizionarioNuovi = Map.difference (Map.fromList trovati) dizionario
        nuovoDizionario = Map.union dizionario dizionarioNuovi
    in if Map.member "X" nuovoDizionario 
        then nuovoDizionario
        else eseguiTutto2 nuovoDizionario input

part2 :: [[String]] -> Maybe (Int,Int)
part2 input =
    let dizionarioFinale = eseguiTutto2 Map.empty input
    in Map.lookup "X" dizionarioFinale 


-- Main
main :: IO ()
main = do
  raw <- readFile "input_07.txt"
  let dati = parse raw
  putStrLn $ "Parte 1: " ++ show (part1 dati)
  putStrLn $ "Parte 2: " ++ show (part2 dati)