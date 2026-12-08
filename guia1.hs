import Control.Arrow (ArrowZero(zeroArrow))
import Data.Foldable (Foldable(fold))
import GHC.Base (DoubleBox)
import Data.Bifoldable (bifoldl1)

--ejercicio2

curry :: ((a,b) -> c) -> (a -> b -> c)
curry f = \x y -> f(x,y)

uncurry :: (a -> b -> c) -> ((a, b) -> c)
uncurry f = \(x,y) -> f x y

--ejercicio 3

--ejercicio 4
paresDeNat :: [(Int, Int)]
paresDeNat = [(x, s - x) | s <- [0 ..], x <- [0 .. s]] -- paresDeNat4 es nuestra solución final

paresDeNat1 = [(x, y) | x <- [0 ..], y <- [0 ..]]

paresDeNat2 =
  [(x, y) | x <- [0 ..], y <- [0 ..], y <= x]

paresDeNat3 =
  [(x, y) | x <- [0 ..], y <- [0 .. x]]

paresDeNat4 =
  [(x, s - x) | s <- [0 ..], x <- [0 .. s]]

paresDeNat5 =
  [(x, y) | s <- [0 ..], x <- [0 .. s], y <- [0 .. s], x + y == s]


--ejercicio 5
pitagóricas :: [(Integer, Integer, Integer)]
pitagóricas = [(a, b, c) | a <- [1..], b <- [1..], c <- [1..], a^2 + b^2 == c^2]

--ejercicio 6
listasQueSuman :: Int -> [[Int]]
listasQueSuman 0 = [[]]
listasQueSuman n = [x:xs | x <- [1..n], xs <- listasQueSuman (x-n)]

--ejercicio 7
listasPositivos :: [[Int]]
listasPositivos = concatMap listasQueSuman [0..]

--ejercicio 8
--I
menosCinco :: [String] -> [String]
menosCinco [] = []
menosCinco xs = filter ((<5) . length) xs

listaAprobados :: Integral a => [a] -> [Bool]
listaAprobados [] = []
listaAprobados xs = map (>= 6) xs

paresCuadrados :: Integral a => [a] -> [a]
paresCuadrados [] = []
paresCuadrados xs = map (^2) (filter ((== 0) . mod 2) xs)
--II
sumFold :: Num a => [a] -> a
sumFold = foldr (+) 0

elemFold :: Eq a => a -> [a] -> Bool
elemFold e = foldr (\x rec -> x == e || rec) (False)

masmasFold :: [a] -> [a] -> [a]
masmasFold xs ys = foldr (:) ys xs

filterFold :: (a -> Bool) -> [a] -> [a]
filterFold f = foldr (\x rec -> if f x then x : rec else rec) []

mapFold :: (a -> b) -> [a] -> [b]
mapFold f = foldr (\x rec -> f x : rec) []

--III
mejorSegun :: (a -> a -> Bool) -> [a] -> a
mejorSegun f = foldr1 (\x y -> if f x y then x else y)

--IV
sumasParciales :: Num a => [a] -> [a]
sumasParciales [] = []
sumasParciales (x:xs) = reverse (foldl (\e y -> (y + head e) : e) [x] xs)

--V
sumaAlt:: Num a => [a] -> a
sumaAlt = foldr (-) 0

--VI
sumaAlt2:: Num a => [a] -> a
sumaAlt2 = foldl (flip (-)) 0

--VII
componerTodas :: [a -> a] -> (a -> a)
componerTodas = foldr (.) id

--ejercicio 9
permutaciones :: [a] -> [[a]]
permutaciones = foldr (\x rec -> concatMap (\perm -> [take i perm ++ [x] ++ drop i perm | i <- [0 .. length perm]]) rec) [[]]

partes :: [a] -> [[a]]
partes = foldr (\x rec -> rec ++ map (x:) rec) [[]]

prefijos :: [a] -> [[a]]
prefijos = foldr (\x rec -> [] : map (x:) rec) [[]]

recr :: (a -> [a] -> b -> b) -> b -> [a] -> b
recr _ z []     = z
recr f z (x:xs) = f x xs (recr f z xs)

sublistas :: [a] -> [[a]]
sublistas = recr (\x xs rec -> map (x:) (prefijos xs) ++ rec) [[]]

--Ejercicio 10
--a
recr :: (a -> [a] -> b -> b) -> b -> [a] -> b 
recr _ z [] = z 
recr f z (x : xs) = f x xs (recr f z xs)

sacarUna :: Eq a => a -> [a] -> [a]
sacarUna e = recr (\x xs ys -> if x == e then xs else x : ys) [] 
--b
--RESOLVER
--c
insertarOrdenado :: Ord a => a -> [a] -> [a]
insertarOrdenado e = recr (\x xs rec -> if e <= x then e : x : xs else x:rec) [e]

--Ejercicio 11
{- 
ElementosEnPosiciones pares usa recurcion global.


-}

--ejercicio 12
mapPares :: (a -> b -> c) -> [(a, b)] -> [c]
mapPares f = map (uncurry f)

armarPares :: [a] -> [b] -> [(a, b)]
armarPares = foldr (\x rec ys -> case ys of
                                   []     -> []
                                   (y:ys') -> (x, y) : rec ys')
                   (const [])

                   mapDoble :: (a -> b -> c) -> [a] -> [b] -> [c]
mapDoble f xs ys = mapPares f (armarPares xs ys)

--ejercicio 13
sumaMat :: [[Int]] -> [[Int]] -> [[Int]]
sumaMat = zipWith (zipWith (+))

trasponer :: [[Int]] -> [[Int]]
trasponer = foldr (\xs rec -> if null rec
                                then map (:[]) xs
                                else zipWith (:) xs rec) []

--Ejercicio 14
data Nat = Zero | Succ Nat

foldNat:: (a -> a) -> a -> Int -> a
foldNat f z 0 = z
foldNat f z n = f (foldNat f z (n-1))

potencia:: Int -> Int -> Int
potencia a = foldNat (* a) 1

--Ejercicio 15
genLista :: a -> (a -> a) -> Integer -> [a]
genLista k f n = k : genLista (f k) f (n-1)

desdeHasta :: Integer -> Integer -> [Integer]
desdeHasta i j = genLista i (+ 1) (j-i)

--ejercicio 16
data Polinomio a = X
  | Cte a
  | Suma (Polinomio a) (Polinomio a)
  | Prod (Polinomio a) (Polinomio a)

foldPoli :: b -> (a -> b) -> (b -> b -> b) -> (b -> b -> b) -> Polinomio a -> b
foldPoli fx fcte fsuma fprod  poli = case poli of
  X -> fx
  Cte a -> fcte a
  Suma p1 p2 -> fsuma (rec  p1) (rec p2)
  Prod p1 p2 -> fprod (rec p1) (rec p2)
  where rec = foldPoli fx fcte fsuma fprod

evaluar :: Num a => a -> Polinomio a -> a
evaluar n = foldPoli n id (+) (*)

--Ejercicio 17
data AB a = Nil | Bin (AB a) a (AB a)

foldAB :: (b -> a -> b -> b) -> b -> AB a -> b
foldAB f z Nil = z
foldAB f z (Bin i r d) = f (foldAB f z i) r (foldAB f z d)

recAB :: (AB a -> a -> AB a -> b -> b -> b) -> b -> AB a -> b
recAB f z Nil = z
recAB f z (Bin i r d) = f i r d (recAB f z i) (recAB f z d)

esNil :: AB a -> Bool
esNil Nil = True
esNil _ = False

esNil2 :: AB a -> Bool
esNil2 a = case a of
  Nil -> True
  _ -> False

altura :: AB a -> Int
altura = foldAB (\rec1 n rec2 -> 1 + max rec1 rec2) 0

cantNodos :: AB a -> Int
cantNodos = foldAB (\rec1 n rec2 -> rec1 + 1 + rec2) 0

mejorEntre :: (a -> a -> Bool) -> a -> Maybe a -> a
mejorEntre _ x Nothing  = x
mejorEntre p x (Just y) = if p x y then x else y

mejorSegúnAB :: (a -> a -> Bool) -> AB a -> a
mejorSegúnAB p = fromJust . foldAB (\ri r rd -> Just (mejorEntre p (mejorEntre p r ri) rd)) Nothing
  where
    fromJust (Just x) = x
    fromJust Nothing  = error "mejorSegún: árbol vacío"

esABB :: Ord a => AB a -> Bool
esABB = recAB (\i r d recI recD -> recI && recD && cumpleIzq i r && cumpleDer r d) True
  where
    cumpleIzq Nil _ = True
    cumpleIzq t   r = mejorSegúnAB (>) t <= r

    cumpleDer _ Nil = True
    cumpleDer r t   = r < mejorSegúnAB (<) t

--ejercicio 18
ramas :: AB a -> [[a]]
ramas = foldAB (\ri r rd -> if null ri && null rd then [[r]] else map (r:) (ri ++ rd)) []

cantHojas :: AB a -> Int
cantHojas = foldAB (\ri _ rd -> if ri == 0 && rd == 0 then 1 else ri + rd) 0

espejo :: AB a -> AB a
espejo = foldAB (\ri r rd -> Bin rd r ri) Nil

mismaEstructura :: AB a -> AB b -> Bool
mismaEstructura = foldAB (\ri _ rd t2 -> case t2 of
                                           Nil          -> False
                                           Bin i2 _ d2  -> ri i2 && rd d2)
                         esNil
  where
    esNil Nil = True
    esNil _   = False

--ejercicio 19
data AIH a = Hoja a | Bin (AIH a) (AIH a)

foldAIH :: (a -> b) -> (b -> b -> b) -> AIH a -> b
foldAIH fHoja _    (Hoja x)  = fHoja x
foldAIH fHoja fBin (Bin i d) = fBin (foldAIH fHoja fBin i) (foldAIH fHoja fBin d)

altura :: AIH a -> Integer
altura = foldAIH (const 1) (\ri rd -> 1 + max ri rd)

tamaño :: AIH a -> Integer
tamaño = foldAIH (const 1) (+)

arbolesDeTamaño :: Integer -> [AIH ()]
arbolesDeTamaño 1 = [Hoja ()]
arbolesDeTamaño n = [Bin i d | k <- [1 .. n - 1], i <- arbolesDeTamaño k, d <- arbolesDeTamaño (n - k)]

todosLosAIH :: [AIH ()]
todosLosAIH = concatMap arbolesDeTamaño [1..]

--ejercicio 20
data RoseTree a = Rose a [RoseTree a]

foldRose :: (a -> [b] -> b) -> RoseTree a -> b
foldRose f (Rose x hijos) = f x (map (foldRose f) hijos)

hojas :: RoseTree a -> [a]
hojas = foldRose (\x recs -> if null recs then [x] else concat recs)

distancias :: RoseTree a -> [Int]
distancias = foldRose (\_ recs -> if null recs then [0] else map (+1) (concat recs))

altura :: RoseTree a -> Int
altura = foldRose (\_ recs -> if null recs then 1 else 1 + maximum recs)

--ejercicio 21
data HashSet a = Hash (a -> Integer) (Integer -> [a])

vacío :: (a -> Integer) -> HashSet a
vacío f = Hash f (const [])

pertenece :: Eq a => a -> HashSet a -> Bool
pertenece x (Hash f t) = elem x (t (f x))

agregar :: Eq a => a -> HashSet a -> HashSet a
agregar x s@(Hash f t)
  | pertenece x s = s
  | otherwise     = Hash f (\k -> if k == f x then x : t k else t k)

intersección :: Eq a => HashSet a -> HashSet a -> HashSet a
intersección (Hash f1 t1) s2 = Hash f1 (\k -> filter (`pertenece` s2) (t1 k))

foldr1 :: (a -> a -> a) -> [a] -> a
foldr1 f = fromMaybe (error "foldr1: lista vacía") . foldr paso Nothing
  where
    paso x Nothing  = Just x
    paso x (Just r) = Just (f x r)

    fromMaybe def Nothing  = def
    fromMaybe _   (Just x) = x

--ejercicio 22
data Buffer a = Empty | Write Int a (Buffer a) | Read Int (Buffer a) deriving Show

foldBuffer :: b -> (Int -> a -> b -> b) -> (Int -> b -> b) -> Buffer a -> b
foldBuffer z fw fr b = case b of
  Empty -> z
  Write nw aw bw -> fw nw aw (foldBuffer z fw fr bw)
  Read nr br -> fr nr (foldBuffer z fw fr br)

recBuffer :: b -> (Int -> a -> Buffer a -> b -> b) -> (Int -> Buffer a -> b -> b) -> Buffer a -> b
recBuffer z fw fr b = case b of
  Empty -> z
  Write nw aw bw -> fw nw aw bw (recBuffer z fw fr bw)
  Read nr br -> fr nr br (recBuffer z fw fr br)

quitar :: Int -> [Int] -> [Int]
quitar n = foldr (\x rec -> if x == n then rec else x : rec) [] 

pertenece :: Int -> [Int] -> Bool
pertenece n = foldr (\x rec -> x == n || rec) False

posicionesOcupadas :: Buffer a -> [Int]
posicionesOcupadas = foldBuffer [] (\i x rc -> i : quitar i rc) (\i rc -> quitar i rc)

contenido::Int -> Buffer a -> Maybe a
contenido n = foldBuffer Nothing (\i x rc -> if i == n then Just x else rc) (\i rc -> if i == n then Nothing else rc)

puedeCompletarLecturas::Buffer a -> Bool
puedeCompletarLecturas = recBuffer True (\i x br rc -> rc) (\i br rc -> pertenece i (posicionesOcupadas br) && rc)

deshacer::Buffer a -> Int -> Buffer a
deshacer = recBuffer (\n -> Empty) (\i x br rc n -> if n > 0 then rc (n-1) else Write i x br) (\i br rc n -> if n > 0 then rc (n-1) else Read i br)