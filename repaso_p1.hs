import Control.Exception (ArrayException(UndefinedElement))
paresDeNat :: [(Int,Int)]
paresDeNat = [(x,s-x) | s <- [1..], x <- [0..s]]

pitagóricas :: [(Integer,Integer,Integer)]
pitagóricas = [(a,b,s-a-b) | s <- [3..], a <- [1..s], b <- [1..s-a], a^2 + b^2 == (s-a-b)^2]
{- 
pitagóricas :: [(Integer, Integer, Integer)]
pitagóricas = [(a, b, c) | c <- [1..], b <- [1..c], a <- [1..b], a^2 + b^2 == c^2]
-}

listasQueSuman :: Int -> [[Int]]
listasQueSuman n = [[]]



menosCinco :: [String] -> [String]
menosCinco = filter (\s -> length s < 5)

aprobados :: [Int] -> [Bool]
aprobados = map (>6)

numParesAlCuadrado :: [Int] -> [Int]
numParesAlCuadrado l = map (\x -> x*x) (filter ((==0). flip mod 2) l)

sum :: [Int] -> Int
sum = foldr (+) 0
elem :: Eq a => a -> [a] -> Bool
elem e = foldr ((||).(==e)) False