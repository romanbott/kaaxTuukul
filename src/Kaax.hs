module Kaax where

mapea :: (a -> b) -> [a] -> [b]
mapea _ [] = []
mapea f (hd : tl) = f hd : mapea f tl

filtraMapea :: (a -> Maybe b) -> [a] -> [b]
filtraMapea _ [] = []
filtraMapea f (hd : tl) = case f hd of
  Just x -> x : filtraMapea f tl
  Nothing -> filtraMapea f tl

acumula :: (a -> b -> b) -> [a] -> b -> b
acumula _ [] x = x
acumula f (hd : tl) x = acumula f tl (f hd x)

acumulaD :: (a -> b -> b) -> [a] -> b -> b
acumulaD _ [] x = x
acumulaD f (hd : tl) x = f hd (acumulaD f tl x)

reversa :: [a] -> [a]
reversa lst = acumula (:) lst []

maximo :: [Int] -> Int
maximo lst = acumula maxDos lst minBound
  where
    maxDos x y
      | x > y = x
      | otherwise = y

data Tree a
  = Node a [Tree a]
  deriving (Show, Eq)

cantidadElementos :: Tree a -> Int
cantidadElementos n = cantidadElementosAc n 0

cantidadElementosAc :: Tree a -> Int -> Int
cantidadElementosAc (Node _ chl) x = acumula cantidadElementosAc chl 0 + x + 1

buscaF :: (Eq a) => a -> Tree a -> Bool -> Bool
buscaF _ _ True = True
buscaF x (Node y chl) False
  | x == y = True
  | otherwise = acumula (buscaF x) chl False

busca :: (Eq a) => Tree a -> a -> Bool
busca n x = buscaF x n False

altura :: Tree a -> Int
altura (Node _ []) = 1
altura (Node _ chl) = 1 + maximo (mapea altura chl)

espejo :: Tree a -> Tree a
espejo (Node x chl) = (Node x (reversa (mapea espejo chl)))

podarF :: Int -> Tree a -> Maybe (Tree a)
podarF depth (Node x chl)
  | depth < 0 = Nothing
  | otherwise = Just (Node x (filtraMapea (podarF (depth - 1)) chl))

podar :: Tree a -> Int -> Maybe (Tree a)
podar t d = podarF d t

elementosProfundidadF :: Int -> Tree a -> [a]
elementosProfundidadF depth (Node x chl)
  | depth < 0 = []
  | depth == 0 = [x]
  | otherwise = acumula (++) (mapea (elementosProfundidadF (depth - 1)) chl) []

elementosProfundidad :: Tree a -> Int -> [a]
elementosProfundidad t d = elementosProfundidadF d t

preorden :: Tree a -> [a]
preorden (Node x chl) = x : acumula (++) (mapea preorden (reversa chl)) []

postorden :: Tree a -> [a]
postorden (Node x chl) = acumula (++) (mapea postorden (reversa chl)) [x]

sumaElementos :: (Num a) => Tree a -> a
sumaElementos (Node x chl) = acumula (+) (mapea sumaElementos chl) x

-- busca (Node x []) y = x == y
-- busca (Node x (hd:tl)) = x == y or  (acumula (or) )
--

-- buscaAc :: (Eq a) => Tree a -> a -> Bool -> Bool
-- buscaAc _ _ True = True
-- buscaAc (Node x chl) y False = acumula buscaAc
