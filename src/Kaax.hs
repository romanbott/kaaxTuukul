module Kaax where

import qualified Propositions as P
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

data PropNode
  = Variable String
  | Constant Bool
  | OpNot
  | OpAnd
  | OpOr
  | OpImpl
  | OpIIF
  deriving (Eq)

instance Show PropNode where
  show (Constant True) = "Verdadero"
  show (Constant False) = "Falso"
  show (Variable p) = p
  show OpNot = "¬"
  show OpOr = "∨"
  show OpAnd = "∧"
  show OpImpl = "→"
  show OpIIF = " ↔ "

type ASTProp = Tree PropNode

toTree :: P.Prop -> ASTProp
toTree prop = case prop of
  P.Var name -> Node (Variable name) []
  P.Cons b -> Node (Constant b) []
  P.Not p -> Node OpNot [toTree p]
  P.And p q -> Node OpAnd [toTree p, toTree q]
  P.Or p q -> Node OpOr [toTree p, toTree q]
  P.Impl p q -> Node OpImpl [toTree p, toTree q]
  P.Syss p q -> Node OpIIF [toTree p, toTree q]

eval :: P.Estado -> ASTProp -> Maybe Bool
eval e (Node p chl) = case p of
  Variable name -> Just (elem name e)
  Constant val -> Just val
  OpNot -> do
    a <- primero chl
    r <- eval e a
    return (not r)
  OpAnd -> do
    prim <- primero chl
    seg <- segundo chl
    evPrim <- eval e prim
    evSeg <- eval e seg
    return (evPrim && evSeg)
  OpOr -> do
    prim <- primero chl
    seg <- segundo chl
    evPrim <- eval e prim
    evSeg <- eval e seg
    return (evPrim || evSeg)
  OpImpl -> do
    prim <- primero chl
    seg <- segundo chl
    evPrim <- eval e prim
    evSeg <- eval e seg
    return ((not evPrim) || evSeg)
  OpIIF -> do
    prim <- primero chl
    seg <- segundo chl
    evPrim <- eval e prim
    evSeg <- eval e seg
    return ((evPrim && evSeg) || ((not evPrim) && (not evSeg)))

toProp :: ASTProp -> Maybe P.Prop
toProp (Node p chl) = case p of
  Variable name -> Just (P.Var name)
  Constant val -> Just (P.Cons val)
  OpNot -> do
    a <- primero chl
    prop <- toProp a
    return (P.Not prop)
  OpAnd -> combineBinaryOp P.And chl
  OpOr -> combineBinaryOp P.Or chl
  OpImpl -> combineBinaryOp P.Impl chl
  OpIIF -> combineBinaryOp P.Syss chl

combineBinaryOp :: (P.Prop -> P.Prop -> P.Prop) -> [ASTProp] -> Maybe P.Prop
combineBinaryOp constructor chl = do
  prim <- primero chl
  prop1 <- toProp prim
  seg <- segundo chl
  prop2 <- toProp seg
  return (constructor prop1 prop2)
