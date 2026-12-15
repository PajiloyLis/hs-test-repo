{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
       getWidth :: mx -> Int
       getHeight :: mx -> Int
       getElem :: mx -> Int -> Int -> Int
       buildMatrix :: Int -> Int -> ((Int, Int) -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
       getWidth _= 1
       getHeight _ = 1
       getElem x _ _ = x
       buildMatrix _ _ f = f (0, 0)
instance Matrix [[Int]] where
       getWidth [] = 0
       getWidth (x: _) = length x
       getHeight = length
       getElem xs i j = (xs !! i) !! j
       buildMatrix w h f = [[f (i, j) | j <- [0 .. w-1]] | i <- [0 .. h-1] ]
       
instance Matrix (SparseMatrix Int) where
       getWidth = sparseMatrixWidth
       getHeight = sparseMatrixHeight 
       getElem m i j = findWithDefault 0 (i, j) (sparseMatrixElements m) 
       buildMatrix w h f = SparseMatrix w h $ 
              fromList [((i, j), val)
                     | j <- [0 .. w-1], 
                     i <- [0 .. h-1],
                     let val = f (i, j), 
                     val /= 0
              ]
-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = buildMatrix w w (\(i, j) -> if i == j then 1 else 0)
-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = buildMatrix w h (\_ -> 0)
-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b 
       | getWidth a /= getHeight b = error "Width of first matrix not equal to height of second"
       | otherwise = buildMatrix (getWidth b) (getHeight a) 
       (\(i, j) -> sum [getElem a i k * getElem b k j 
       | k <- [0 .. getWidth a - 1]])
-- Определитель матрицы
minor :: Matrix m => m -> Int -> Int -> m
minor m r c = buildMatrix (getWidth m - 1) (getHeight m - 1)
       (\(i, j) -> let curI = if i < r then i else i+1
                       curJ = if j < c then j else j+1
                   in getElem m curI curJ)

determinant :: Matrix m => m -> Int
determinant m 
       | getWidth m /= getHeight m = error "Matrix must be square"
       | getWidth m == 1 = getElem m 0 0
       | getWidth m == 2 = (getElem m 0 0) * (getElem m 1 1) - 
                            (getElem m 1 0) * (getElem m 0 1)
       | otherwise = sum [(if even j then 1 else -1) * 
       (getElem m 0 j) * determinant (minor m 0 j) 
       | j <- [0 .. getWidth m - 1]]
