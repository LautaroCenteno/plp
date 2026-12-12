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
listasQueSuman 0 = [[]]
listasQueSuman n = [x:xs | x <- [1..n], xs <- listasQueSuman (n-x)]

todasLasListas :: [[Int]]
todasLasListas = concatMap listasQueSuman [0..]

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
masMas :: [Int] -> [Int] -> [Int]
masMas= foldr (\x rec ys -> x : rec ys) id
filter2 :: (a -> Bool) -> [a] -> [a]
filter2 f = foldr (\x rec -> if f x then x:rec else rec) []
map2 :: (a -> b) -> [a] -> [b]
map2 f = foldr ((:).f) []

mejorSegún :: (a -> a -> Bool) -> [a] -> a
mejorSegún f = foldr1 (\x rec -> if f x rec then x else rec)

sumasParciales :: Num a =>  [a] -> [a]
sumasParciales = flip (\xs f -> f xs 0) (foldr (\x rec s -> (s+x) : rec (s+x)) (const []))

sumaAlt :: [Int] -> Int
sumaAlt = foldr (-) 0

sumaAltInversa :: [Int] -> Int
sumaAltInversa = (0-).foldr (-) 0

componerTodas :: [a -> a] -> a -> a
componerTodas = foldr (.) id

permutaciones :: [a] -> [[a]]
permutaciones = undefined