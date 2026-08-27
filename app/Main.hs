module Main where
import Sat

main :: IO ()
main = do file <- readFile "./app/input/input"
          putStrLn $ show $ sat $ comp file

comp :: String -> CNF
comp str = map ((map compLiteral) . words) $ lines str

compLiteral :: String -> Literal 
compLiteral ('-' : t) = (N t)
compLiteral t = (P t)
