{-# OPTIONS_GHC -Wno-type-defaults #-}

module Main (main) where

import Kaax
import qualified Propositions as P
import Test.Hspec
import Test.Hspec.Runner (defaultConfig, hspecWith)
import Utility.Helper

-- --- Definiciones de Nodos ---
-- Usando 'Int' como valor genérico para las pruebas estructurales.

-- n0:
-- Elementos: 1, Altura: 1
n0 :: Tree Int
n0 = Node 0 []

-- n1:
-- Elementos: 2, Altura: 2
n1 :: Tree Int
n1 = Node 1 [n0]

-- n2:
-- Elementos: 3, Altura: 2
n2 :: Tree Int
n2 = Node 2 [n0, n0]

-- n3:
-- Elementos: 7, Altura: 3
n3 :: Tree Int
n3 =
  Node
    3
    [ n0,
      n1,
      n2
    ]

-- n3_espejo: espejo de n3
n3_espejo :: Tree Int
n3_espejo =
  Node
    3
    [ n2,
      n1,
      n0
    ]

-- n3_podado: n3 podado a profundidad máxima 0 (solo queda el nodo raíz)
n3_podado :: Tree Int
n3_podado = Node 3 []

-- n3_podado1: n3 podado a profundidad máxima 1 (raíz y sus hijos directos)
n3_podado1 :: Tree Int
n3_podado1 =
  Node
    3
    [ Node 0 [],
      Node 1 [],
      Node 2 []
    ]

-- n4: Árbol complejo utilizado para pruebas de recorrido/suma.
-- Preorden: [10, 5, 3, 1, -1, 0, 7, 8]. Suma: 33. Altura: 4.
n4 :: Tree Int
n4 =
  Node
    10
    [ Node
        5
        [Node 3 [], Node 1 [Node (-1) [], Node 0 []]],
      Node 7 [],
      Node 8 []
    ]

-- Proposiciones
p :: P.Prop
p = P.Var "p"

q :: P.Prop
q = P.Var "q"

r :: P.Prop
r = P.Var "r"

formTt :: P.Prop
formTt = P.Syss (P.Not (P.Or p q)) (P.And (P.Not p) (P.Not q))

spec :: Spec
spec = do
  describe "cantidadElementos" $ do
    it "devuelve 1 para un nodo hoja simple" $ do
      cantidadElementos n0 `shouldBe` 1

    it "devuelve 2 para un nodo con un hijo (profundidad 2)" $ do
      cantidadElementos n1 `shouldBe` 2

    it "devuelve 3 para un nodo con dos hijos (profundidad 2)" $ do
      cantidadElementos n2 `shouldBe` 3

    it "devuelve 7 para la estructura compleja de múltiples capas n3" $ do
      cantidadElementos n3 `shouldBe` 7

  describe "busca" $ do
    it "devuelve False cuando el elemento no está presente en el árbol" $ do
      busca n3 100 `shouldBe` False

    it "devuelve True cuando el elemento está presente en el nodo raíz" $ do
      busca n0 0 `shouldBe` True

    it "devuelve True cuando el elemento está presente profundamente en el árbol (valor 1)" $ do
      busca n3 1 `shouldBe` True

    it "devuelve False cuando se busca un elemento que no está presente" $ do
      busca n3 50 `shouldBe` False

  describe "altura" $ do
    it "devuelve 1 para un nodo hoja simple (caso base)" $ do
      altura n0 `shouldBe` 1

    it "devuelve 3 para la estructura compleja n3" $ do
      altura n3 `shouldBe` 3

  describe "reversa" $ do
    it "devuelve la lista sin cambios para una lista de un solo elemento" $ do
      reversa [1] `shouldBe` [1]

    it "invierte una lista de varios elementos" $ do
      reversa [1, 2, 3] `shouldBe` [3, 2, 1]

  describe "filtraMapea" $ do
    let isPositiveSumOne f = if f > 0 then Just (f + 1) else Nothing
    it "filtra los números no positivos, suma uno y conserva el orden" $ do
      filtraMapea isPositiveSumOne [0, 1, -1, 2] `shouldBe` [2, 3]

    it "devuelve una lista vacía cuando todos los elementos son filtrados" $ do
      filtraMapea isPositiveSumOne [0, -1, -5] `shouldBe` ([] :: [Int])

  describe "espejo" $ do
    it "devuelve el nodo sin cambios para un nodo hoja simple (sin hijos que invertir)" $ do
      espejo n0 `shouldBe` n0

    it "devuelve la estructura reflejada para el nodo complejo n3" $ do
      espejo n3 `shouldBe` n3_espejo

  describe "podar" $ do
    it "poda n3 hasta dejar solo el nodo raíz cuando la profundidad máxima es 0" $ do
      podar n3 0 `shouldBe` Just n3_podado

    it "poda n3 hasta dejar la raíz y los hijos directos cuando la profundidad máxima es 1" $ do
      podar n3 1 `shouldBe` Just n3_podado1

  describe "elementosProfundidad" $ do
    it "devuelve el elemento raíz en la profundidad 0" $ do
      elementosProfundidad n3 0 `shouldBe` [3]

    it "devuelve todos los elementos en la profundidad 1" $ do
      elementosProfundidad n3 1 `shouldBe` [2, 1, 0]

    it "devuelve todos los elementos en la profundidad 2" $ do
      elementosProfundidad n3 2 `shouldBe` [0, 0, 0]

    it "devuelve una lista vacía para una profundidad mayor a la altura del árbol" $ do
      elementosProfundidad n3 5 `shouldBe` []

  describe "preorden" $ do
    -- Test Case 1: Base case (empty list of children)
    it "devuelve los elementos en recorrido Pre-orden para n3" $ do
      preorden n3 `shouldBe` [3, 0, 1, 0, 2, 0, 0]
    it "devuelve los elementos en recorrido Pre-orden para n4" $ do
      preorden n4 `shouldBe` [10, 5, 3, 1, -1, 0, 7, 8]

  describe "postorden" $ do
    -- Test Case 1: Base case (empty list of children)
    it "devuelve los elementos en recorrido Post-orden para n3" $ do
      postorden n3 `shouldBe` [0, 0, 1, 0, 0, 2, 3]
    it "devuelve los elementos en recorrido Post-orden para n4" $ do
      postorden n4 `shouldBe` [3, -1, 0, 1, 5, 7, 8, 10]

  describe "sumaElementos " $ do
    it "devuelve la suma de todos los elementos en el árbol n3" $ do
      sumaElementos n3 `shouldBe` 6
    it "devuelve la suma de todos los elementos en el árbol n4" $ do
      sumaElementos n4 `shouldBe` 33

  describe "toTree" $ do
    it "convierte variables" $ do
      toTree (P.Var "p") `shouldBe` Node (Variable "p") []
    it "convierte constantes" $ do
      toTree (P.Cons True) `shouldBe` Node (Constant True) []
    it "convierte ands" $ do
      toTree (P.And p q) `shouldBe` Node (OpAnd) [Node (Variable "p") [], Node (Variable "q") []]
    it "convierte fórmula compleja" $ do
      toTree (P.Syss (P.And p (P.Impl q r)) (P.Not r)) `shouldBe` Node (OpIIF) [Node (OpAnd) [Node (Variable "p") [], Node (OpImpl) [Node (Variable "q") [], Node (Variable "r") []]], Node (OpNot) [Node (Variable "r") []]]

  describe "eval" $ do
    it "Falla en arbol mal formado" $ do
      eval [] (Node OpNot []) `shouldBe` Nothing
      eval [] (Node OpAnd [leaf (Variable "p")]) `shouldBe` Nothing

    it "Evalua AST de variable" $ do
      eval ["p"] (toTree p) `shouldBe` Just True

    it "Evalua AST de Not" $ do
      eval ["p"] (toTree (P.Not p)) `shouldBe` Just False
      eval [] (toTree (P.Not p)) `shouldBe` Just True

    it "Evalua AST de And" $ do
      eval ["p"] (toTree (P.And p q)) `shouldBe` Just False
      eval ["p", "q"] (toTree (P.And p q)) `shouldBe` Just True

    it "Evalua AST de Or" $ do
      eval ["p"] (toTree (P.Or p q)) `shouldBe` Just True
      eval [] (toTree (P.Or p q)) `shouldBe` Just False

    it "Evalua AST de Impl" $ do
      eval ["p"] (toTree (P.Impl p q)) `shouldBe` Just False
      eval [] (toTree (P.Impl p q)) `shouldBe` Just True

    it "Evalua AST de Syss" $ do
      eval ["p"] (toTree (P.Syss p q)) `shouldBe` Just False
      eval [] (toTree (P.Syss p q)) `shouldBe` Just True
      eval ["p", "q"] (toTree (P.Syss p q)) `shouldBe` Just True

    it "Evalua AST de fórmula" $ do
      eval ["p"] (toTree formTt) `shouldBe` Just True

  describe "toProp" $ do
    it "Falla en arbol mal formado" $ do
      toProp (Node OpNot []) `shouldBe` Nothing
      toProp (Node OpAnd [leaf (Variable "p")]) `shouldBe` Nothing

    it "es inverso a toTree" $ do
      toProp (toTree (P.Syss (P.And p (P.Impl q r)) (P.Not r))) `shouldBe` Just (P.Syss (P.And p (P.Impl q r)) (P.Not r))

main :: IO ()
main = hspecWith defaultConfig spec
