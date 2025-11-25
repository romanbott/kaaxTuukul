module Utility.Helper where

-- | Aplica una función 'f' a cada elemento de una lista, produciendo una nueva lista.
-- | Es el equivalente de la función estándar 'map'.
--
-- === Ejemplo
--
-- > mapea (*2) [1, 2, 3]
-- [2, 4, 6]
mapea :: (a -> b) -> [a] -> [b]
mapea _ [] = []
mapea f (hd : tl) = f hd : mapea f tl

-- | Aplica una función 'f' que devuelve 'Maybe b' a cada elemento de una lista.
-- | Solo los resultados que son 'Just x' se incluyen en la lista resultante.
-- | Los resultados 'Nothing' se filtran.
--
-- === Ejemplo
--
-- > let safeDiv10 x = if x == 0 then Nothing else Just (10 `div` x)
-- > filtraMapea safeDiv10 [2, 5, 0, 10]
-- [5, 2, 1]
filtraMapea :: (a -> Maybe b) -> [a] -> [b]
filtraMapea _ [] = []
filtraMapea f (hd : tl) = case f hd of
  Just x -> x : filtraMapea f tl
  Nothing -> filtraMapea f tl

-- | Realiza un plegado (fold) de izquierda a derecha ('foldl') con una función 'f'
-- | sobre una lista, comenzando con un valor inicial 'x'.
-- |
--
-- === Ejemplo (Como foldl: ((((x + 1) + 2) + 3)))
--
-- > acumula (+) [1, 2, 3] 0
-- 6
acumula :: (a -> b -> b) -> [a] -> b -> b
acumula _ [] x = x
acumula f (hd : tl) x = acumula f tl (f hd x)

-- | Invierte el orden de los elementos en una lista.
-- | Utiliza la función 'acumula'  para la inversión eficiente.
-- |
-- | La función es equivalente a: acumula (:) [1, 2, 3] [] => acumula (:) [2, 3] [1] => ... => [3, 2, 1]
--
-- === Ejemplo
--
-- > reversa [1, 2, 3]
-- [3, 2, 1]
reversa :: [a] -> [a]
reversa lst = acumula (:) lst []

-- | Encuentra el elemento máximo en una lista de enteros.
-- | Utiliza 'acumula' con un valor inicial muy pequeño ('minBound' para 'Int')
-- | y la función auxiliar 'maxDos'.
--
-- === Ejemplo
--
-- > maximo [5, 1, 9, 3]
-- 9
maximo :: [Int] -> Int
maximo lst = acumula maxDos lst minBound
  where
    -- \| Función auxiliar que compara dos números enteros y devuelve el mayor.
    maxDos x y
      | x > y = x
      | otherwise = y

-- | Obtiene el primer elemento de una lista.
-- | Devuelve 'Just x' si la lista no está vacía, o 'Nothing' si está vacía.
--
-- === Ejemplo
--
-- > primero [1, 2, 3]
-- Just 1
-- > primero []
-- Nothing
primero :: [a] -> Maybe a
primero [] = Nothing
primero (x : _) = Just x

-- | Obtiene el segundo elemento de una lista.
-- | Devuelve 'Just x' si la lista tiene al menos dos elementos, o 'Nothing' en caso contrario.
-- | Se implementa como la aplicación de 'primero' a la cola de la lista.
--
-- === Ejemplo
--
-- > segundo [1, 2, 3]
-- Just 2
-- > segundo [1]
-- Nothing
segundo :: [a] -> Maybe a
segundo [] = Nothing
segundo (_ : tl) = primero tl
