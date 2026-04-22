module U11.Solution where

data Liste a = Nil | Cons a (Liste a) deriving (Show, Eq)

instance Functor Liste where
  fmap _ Nil         = Nil
  fmap f (Cons x xs) = Cons (f x) (fmap f xs)

instance Applicative Liste where
  pure x = Cons x (pure x)
  Nil         <*> _           = Nil
  _           <*> Nil         = Nil
  (Cons f fs) <*> (Cons x xs) = Cons (f x) (fs <*> xs)

negateFunctor :: (Functor f, Num a) => f a -> f a
negateFunctor = fmap negate

-- Aufgabe 2: bank monad
type Money   = Int
type Account = (Money, Money)
type Balance = Money

withdraw :: Money -> Account -> Maybe Account
withdraw n (debit, credit)
  | n < 0                    = Nothing
  | credit - (debit + n) < 0 = Nothing
  | otherwise                = Just (debit + n, credit)

deposit :: Money -> Account -> Maybe Account
deposit n (debit, credit)
  | n < 0     = Nothing
  | otherwise = Just (debit, credit + n)

accountState :: Account -> Maybe Balance
accountState (debit, credit) = Just (credit - debit)

-- Aufgabe 3: Box
data Box o = Empty String | Full o deriving (Show, Eq)

instance Functor Box where
  fmap _ (Empty l) = Empty l
  fmap f (Full o)  = Full (f o)

instance Applicative Box where
  pure = Full
  (Empty l) <*> _         = Empty l
  _         <*> (Empty l) = Empty l
  (Full f)  <*> (Full o)  = Full (f o)

instance Monad Box where
  return = pure
  (Empty l) >>= _ = Empty l
  (Full o)  >>= f = f o
