module Part3.Tasks where

import Util (notImplementedYet)
import Data.Function (fix)
import Data.List (sort, group)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f = fix (\ self x -> x : self (f x) ) 

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq [] = 0
mostFreq lst = snd $ maximum $ map (\g -> (length g, head g)) groups
    where
        getDigits x = (mod (abs x) 10) : getDigits (div (abs x) 10)
        allDigits = concatMap getDigits lst
        groups = group $ sort allDigits

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq [] = []
uniq (h:t) = h : uniq (filter (/= h) t)

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f [] = []
grokBy f (h:t) = (key_result, args) : grokBy f others
    where
        key_result = f h
        args = filter (\ arg -> f arg == key_result) t
        others = filter (\ arg -> f arg /= key_result) t

