module Kaax where

import Utility.Helper

data Tree a
  = Node a [Tree a]
  deriving (Eq, Show)

leaf :: a -> Tree a
leaf x = Node x []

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
