module Kaax where

import qualified Propositions as P
import Utility.Helper

-- | El tipo de dato 'Tree a' representa un árbol genérico donde cada nodo
-- | contiene un valor de tipo 'a' y una lista de subárboles.
data Tree a
  = -- | 'Node x children' representa un nodo con el valor 'x' y la lista de subárboles 'children'.
    Node a [Tree a]
  deriving (Eq, Show)

-- | Crea un nodo hoja (un árbol con un solo elemento y sin hijos)
-- | a partir de un valor.
--
-- === Ejemplo
--
-- > leaf 5
-- Node 5 []
leaf :: a -> Tree a
leaf x = Node x []

-- | Calcula la cantidad total de elementos (nodos) en un árbol.
-- | Utiliza una función auxiliar recursiva con un acumulador.
cantidadElementos :: Tree a -> Int
cantidadElementos n = cantidadElementosAc n 0
  where
    -- \| Función auxiliar que acumula el conteo de nodos durante el recorrido.
    cantidadElementosAc (Node _ chl) x = acumula cantidadElementosAc chl x + 1

-- | Busca un elemento 'e' dentro de un árbol 't'.
-- | Devuelve 'True' si el elemento se encuentra, 'False' en caso contrario.
-- | Utiliza la función auxiliar 'buscaF' para la recursión y el manejo de estado.
--
-- === Ejemplo
--
-- > let t = Node 1 [leaf 2, Node 3 [leaf 4]]
-- > busca t 3
-- True
busca :: (Eq a) => Tree a -> a -> Bool
busca t e = buscaF e t False
  where
    -- \| Función auxiliar para la búsqueda. El tercer argumento (Bool)
    -- \| es un indicador de si el elemento ya fue encontrado.
    -- \| Si es 'True', la búsqueda se detiene inmediatamente.
    buscaF _ _ True = True
    buscaF x (Node y chl) False
      | x == y = True
      | otherwise = acumula (buscaF x) chl False

-- | Calcula la altura de un árbol.
-- | La altura de un árbol hoja es 1.
--
-- === Ejemplo
--
-- > let t = Node 1 [leaf 2, Node 3 [leaf 4]]
-- > altura t
-- 3
altura :: Tree a -> Int
altura (Node _ []) = 1
altura (Node _ chl) = 1 + maximo (mapea altura chl)

-- | Refleja un árbol, invirtiendo recursivamente el orden de los hijos de cada nodo.
--
-- === Ejemplo
--
-- > let t = Node 1 [leaf 2, leaf 3]
-- > espejo t
-- Node 1 [Node 3 [],Node 2 []]
espejo :: Tree a -> Tree a
espejo (Node x chl) = (Node x (reversa (mapea espejo chl)))

-- | Poda un árbol 't' a la profundidad 'd' (distancia máxima desde la raíz).
-- | La raíz está en profundidad 0.
-- | Devuelve 'Just Tree a' si la poda es exitosa, o 'Nothing' si la profundidad es inválida (menor que cero).
podar :: Tree a -> Int -> Maybe (Tree a)
podar t d = podarF d t
  where
    -- \| Función auxiliar que realiza la poda.
    -- \| Si 'depth' es 0, mantiene solo la raíz.
    podarF depth (Node x chl)
      | depth < 0 = Nothing
      | otherwise = Just (Node x (filtraMapea (podarF (depth - 1)) chl))

-- | Obtiene una lista con los elementos que se encuentran exactamente en la profundidad 'd'.
-- | La raíz se encuentra en la profundidad 0.
--
-- === Ejemplo
--
-- > let t = Node 'a' [Node 'b' [leaf 'd'], Node 'c' []]
-- > elementosProfundidad t 2
-- ['d']
elementosProfundidad :: Tree a -> Int -> [a]
elementosProfundidad t d = elementosProfundidadF d t
  where
    -- \| Función auxiliar que se llama recursivamente con la profundidad decreciente.
    elementosProfundidadF depth (Node x chl)
      | depth < 0 = []
      | depth == 0 = [x]
      | otherwise = acumula (++) (mapea (elementosProfundidadF (depth - 1)) chl) []

-- | Realiza un recorrido en preorden (primero raíz, luego hijos) en el árbol.
-- | Devuelve una lista con los elementos en el orden del recorrido.
-- | Nota: La implementación asume un recorrido de derecha a izquierda de los hijos
-- | debido al uso de 'reversa chl'.
preorden :: Tree a -> [a]
preorden (Node x chl) = x : acumula (++) (mapea preorden (reversa chl)) []

-- | Realiza un recorrido en postorden (primero hijos, luego raíz) en el árbol.
-- | Devuelve una lista con los elementos en el orden del recorrido.
-- | Nota: La implementación asume un recorrido de derecha a izquierda de los hijos.
postorden :: Tree a -> [a]
postorden (Node x chl) = acumula (++) (mapea postorden (reversa chl)) [x]

-- | Calcula la suma de todos los elementos numéricos en el árbol.
-- | Requiere que el tipo 'a' sea una instancia de 'Num'.
--
-- === Ejemplo
--
-- > let t = Node 10 [leaf 20, Node 30 [leaf 40]]
-- > sumaElementos t
-- 100
sumaElementos :: (Num a) => Tree a -> a
sumaElementos (Node x chl) = acumula (+) (mapea sumaElementos chl) x

-- -----------------------------------------------------------------------------

-- | Árboles de sintaxis abstracta para la lógica proposicional
-- -----------------------------------------------------------------------------

-- | Tipo de datos para los posibles nodos en un Árbol de Sintaxis Abstracta (AST)
-- | de una fórmula proposicional.
data PropNode
  = -- | Una variable proposicional (ej: "p", "q")
    Variable String
  | -- | Una constante booleana (Verdadero o Falso)
    Constant Bool
  | -- | Operador de Negación (¬)
    OpNot
  | -- | Operador de Conjunción (∧)
    OpAnd
  | -- | Operador de Disyunción (∨)
    OpOr
  | -- | Operador de Implicación (→)
    OpImpl
  | -- | Operador de Doble Implicación o Bicondicional (↔)
    OpIIF
  deriving (Eq)

-- | Define cómo se muestran los nodos 'PropNode' como cadenas de texto.
instance Show PropNode where
  show (Constant True) = "Verdadero"
  show (Constant False) = "Falso"
  show (Variable p) = p
  show OpNot = "¬"
  show OpOr = "∨"
  show OpAnd = "∧"
  show OpImpl = "→"
  show OpIIF = " ↔ "

-- | 'ASTProp' es un alias de tipo para un 'Tree PropNode', representando el
-- | Árbol de Sintaxis Abstracta de una proposición.
type ASTProp = Tree PropNode

-- | Convierte una proposición en formato 'P.Prop' (del módulo 'Propositions')
-- | en su Árbol de Sintaxis Abstracta 'ASTProp'.
toTree :: P.Prop -> ASTProp
toTree prop = case prop of
  P.Var name -> Node (Variable name) []
  P.Cons b -> Node (Constant b) []
  P.Not p -> Node OpNot [toTree p]
  P.And p q -> Node OpAnd [toTree p, toTree q]
  P.Or p q -> Node OpOr [toTree p, toTree q]
  P.Impl p q -> Node OpImpl [toTree p, toTree q]
  P.Syss p q -> Node OpIIF [toTree p, toTree q]

-- | Evalúa el 'ASTProp' bajo un 'P.Estado' (una asignación de verdad/modelo).
-- | Devuelve 'Just Bool' con el resultado de la evaluación, o 'Nothing'
-- | si la estructura del AST es inválida (por ejemplo, operador binario sin dos hijos).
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

-- | Convierte un 'ASTProp' de vuelta a una proposición en formato 'P.Prop'.
-- | Devuelve 'Just P.Prop' si la conversión es exitosa, o 'Nothing' si la
-- | estructura del AST no corresponde a una fórmula bien formada.
toProp :: ASTProp -> Maybe P.Prop
toProp (Node p chl) = case p of
  Variable name -> Just (P.Var name)
  Constant val -> Just (P.Cons val)
  OpNot -> do
    a <- primero chl
    prop <- toProp a
    return (P.Not prop)
  OpAnd -> aplicaOperadorBinario P.And chl
  OpOr -> aplicaOperadorBinario P.Or chl
  OpImpl -> aplicaOperadorBinario P.Impl chl
  OpIIF -> aplicaOperadorBinario P.Syss chl
  where
    -- \| Función auxiliar que construye una proposición binaria a partir de dos ASTs hijos.
    aplicaOperadorBinario operador asts = do
      prim <- primero asts
      prop1 <- toProp prim
      seg <- segundo asts
      prop2 <- toProp seg
      return (operador prop1 prop2)
