--Ejercicio 27--
{- Es un ejemplo de arbol en Haskell -}
data Arbol a = Vacio | Nodo a [Arbol a] deriving Show

a1 :: Arbol Int
a1 = Nodo 10 [a11, a12, a13]
  where
  a11 = Nodo 22 [hoja 15, hoja 12]
  a12 = hoja 35
  a13 = Nodo 52 [hoja 33]

hoja :: a -> Arbol a
hoja x = Nodo x []

raiz :: Arbol a -> a
raiz Vacio = error "Raiz de arbol vacio"
raiz (Nodo x _) =x

tamaño :: Arbol a -> Int
tamaño Vacio = 0
tamaño (Nodo _ xs) = 1 + sum (map tamaño xs)

profundidad :: Arbol a -> Integer
profundidad Vacio = 0
profundidad (Nodo _ []) = 1
profundidad (Nodo _ xs) = 1 + maximum (map profundidad xs)
