module Utility.Helper where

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

primero :: [a] -> Maybe a
primero [] = Nothing
primero (x : _) = Just x

segundo :: [a] -> Maybe a
segundo [] = Nothing
segundo (_ : tl) = primero tl
