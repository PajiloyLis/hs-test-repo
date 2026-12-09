module Part4.Tasks where

import Util(notImplementedYet)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :< 

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist lst = foldl (\ acc x -> acc :< x) REmpty lst


-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
    showsPrec _ REmpty = showString "[]"
    showsPrec _ rlist = showChar '[' . showHelp rlist . showChar ']'
        where 
            showHelp (REmpty :< x) = shows x
            showHelp (xs :< x) = showHelp xs . showChar ',' . shows x 
    show rlist = showsPrec 0 rlist ""


instance (Eq a) => Eq (ReverseList a) where
    (==) REmpty REmpty = True
    (==) REmpty a = False
    (==) a REmpty = False
    (==) (xs:<x) (ys:<y) = (x == y && xs == ys)
    (/=) REmpty REmpty = False
    (/=) REmpty a = True
    (/=) a REmpty = True
    (/=) (xs:<x) (ys:<y) = (x /= y || xs /= ys) 

instance Semigroup (ReverseList a) where
    (<>) first REmpty = first
    (<>) first (xs :< x) = (first <> xs) :< x

instance Monoid (ReverseList a) where
    mempty = REmpty
    mappend = (<>)
    mconcat lst = foldr (<>) REmpty lst

instance Functor ReverseList where
    fmap f REmpty = REmpty
    fmap f (xs :< x) = fmap f xs :< f x

instance Applicative ReverseList where
    pure val = REmpty :< val
    (<*>) REmpty _ = REmpty
    (<*>) (fs :< f) lst = (fs <*> lst) <> (fmap f lst)

instance Monad ReverseList where
    return = pure
    (>>=) REmpty _ = REmpty
    (>>=) (xs :< x) f = (xs >>= f) <> (f x)
