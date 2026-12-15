module Part2.Tasks where

import Util(notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
         | Variable    { varName :: String }        -- переменная
         | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
            deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) lhv rhv = BinaryTerm Plus lhv rhv
infixl 6 |+|
(|-|) :: Term -> Term -> Term
(|-|) lhv rhv = BinaryTerm Minus lhv rhv
infixl 6 |-|
(|*|) :: Term -> Term -> Term
(|*|) lhv rhv = BinaryTerm Times lhv rhv
infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement (IntConstant c) = IntConstant c

replaceVar varName replacement (Variable var)
   | var == varName     = replacement
   | otherwise          = Variable var

replaceVar varName replacement (BinaryTerm op l r) =
   BinaryTerm op (replaceVar varName replacement l) (replaceVar varName replacement r)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
applyOperation:: BinaryOp -> Int -> Int -> Int
applyOperation op a b 
   | op == Plus   = a + b 
   | op == Minus  = a - b 
   | op == Times  = a * b 

evaluate :: Term -> Term
evaluate (IntConstant c) = IntConstant c
evaluate (Variable v) = Variable v
evaluate (BinaryTerm op l r) = 
   let
      l' = evaluate l
      r' = evaluate r
   in case (l', r') of
      (IntConstant lv, IntConstant rv) -> IntConstant (applyOperation op lv rv)
      _ -> BinaryTerm op l' r'
