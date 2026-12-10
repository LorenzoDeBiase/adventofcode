-- Part 1:
inserisciStringa:: String -> Int -> String 
inserisciStringa stringa k = stringa ++ reverse ( take k (drop (k -1) stringa))


part1 :: String -> Int -> Int -> Int -> String
part1 stringa k inizio fine  = if (length stringa) < (inizio + fine) then part1 (inserisciStringa stringa k) (k+1) inizio fine else take fine (drop (inizio-1) stringa)


-- Part 2:


inserisciStringa2:: String -> Int -> String 
inserisciStringa2 stringa k = stringa ++ reverse ( take k stringa)


part2 :: String -> Int -> Int -> Int -> String
part2 stringa k inizio fine  = if ((length stringa)+k)<(inizio+fine) then part2 (drop 1 (inserisciStringa2 stringa k)) (k+1) (inizio-1) fine else take fine  stringa


-- Main
main :: IO ()
main = do
  print (inserisciStringa2 (drop 2 (inserisciStringa2 (drop 1 (inserisciStringa2 "abcde" 1)) 2) ) 3)
  putStrLn $ "Parte 1: " ++ show (part1 "thbdfwsv" 1 1458 16)
  --putStrLn $ "Parte 2: " ++ show (part2 "thbdfwsv" 1 (100000000000000+1458) 16)