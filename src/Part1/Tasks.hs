module Part1.Tasks where

import Util(notImplementedYet)

-- синус числа (формула Тейлора)
myPow1 :: Double -> Integer -> Double
myPow1 x n
    | n == 0    = 1
    | n < 0     = 1 / myPow1 x (-n)
    | odd n     = x * myPow1 x (n - 1)
    | otherwise = let b = myPow1 x (n `div` 2) in b * b

myFact :: Integer -> Double
myFact x
    | x == 0    = 1.0
    | otherwise = fromInteger x * myFact (x - 1)

mySin :: Double -> Double
mySin x = mySin' 1 0
    where 
        x' = x - 2 * pi * fromIntegral (truncate (x / (2 * pi)))
        mySin' :: Integer -> Double -> Double
        mySin' n res
            | abs next_add < 1e-4   = res
            | otherwise             = mySin' (n + 1) (res + next_add)
            where
                next_add = (myPow1 (-1.0) (n - 1)) * ((myPow1 x' (2 * n - 1)) / (myFact (2 * n - 1)))

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = myCos' 0 0
    where 
        x' = x - 2 * pi * fromIntegral (truncate (x / (2 * pi)))
        myCos' :: Integer -> Double -> Double
        myCos' n res
            | abs next_add < 1e-4   = res
            | otherwise             = myCos' (n + 1) (res + next_add)
            where
                next_add = (myPow1 (-1.0) n) * ((myPow1 x' (2 * n)) / (myFact (2 * n )))

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a b = myGCD' (abs a) (abs b)
    where 
        myGCD' a b
            | b == 0    = a
            | otherwise = myGCD b (mod a b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year =
    month >= 1 && month <= 12 && day >= 1 && day <= daysInMonth month year
    where
        isLeapYear :: Integer -> Bool
        isLeapYear year =  (((mod year 4) == 0) && ((mod year 100) /= 0)) || ((mod year 400) == 0)
        daysInMonth :: Integer -> Integer -> Integer
        daysInMonth month year
            | month == 2                            = if isLeapYear year then 29 else 28
            | elem month [1, 3, 5, 7, 8, 10, 12]    = 31
            | elem month [4, 6, 9, 11]              = 30
            | otherwise                         = 0

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x n
    | n == 0    = 1
    | n < 0     = 1 `div` myPow x (-n)
    | odd n     = x * myPow x (n - 1)
    | otherwise = let b = myPow x (n `div` 2) in b * b

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime x = isPrime' x 2
    where 
        isPrime' :: Integer -> Integer -> Bool
        isPrime' n i
            | i * i > n         = True
            | mod n i == 0    = False
            | otherwise         = isPrime' n (i + 1)


type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea [] = 0
shapeArea [_] = 0
shapeArea points = abs (sum products) / 2
    where 
        shifted_points = tail points ++ [head points]
        product (x1, y1) (x2, y2) = x1 * y2 - x2 * y1
        products = zipWith product points shifted_points


-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник

maxOfThree :: (Ord a) => a -> a -> a -> a
maxOfThree a b c = max a (max b c)

triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
    | a + b <= c || c <= abs (a - b) 
        || a + c <= b || c <= abs (a - b)
        || b + c <= a || a <= abs (b - c)
        = -1
    | (a * a + b * b + c * c - 2 * ms * ms) > 0.0    = 1
    | (a * a + b * b + c * c - 2 * ms * ms) < 0.0    = 0
    | otherwise                                 = 2
    where
        ms = maxOfThree a b c
