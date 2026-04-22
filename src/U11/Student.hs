module U11.Student where

data Liste a = Nil | Cons a (Liste a) deriving (Show, Eq)

instance Functor Liste where
  fmap _ _ = undefined

instance Applicative Liste where
  pure _ = undefined
  _ <*> _ = undefined

negateFunctor :: (Functor f, Num a) => f a -> f a
negateFunctor = undefined

type Money   = Int
type Account = (Money, Money)
type Balance = Money

withdraw :: Money -> Account -> Maybe Account
withdraw n acc = undefined

deposit :: Money -> Account -> Maybe Account
deposit n acc = undefined

accountState :: Account -> Maybe Balance
accountState acc = undefined

data Box o = Empty String | Full o deriving (Show, Eq)

instance Functor Box where
  fmap _ _ = undefined

instance Applicative Box where
  pure = undefined
  _ <*> _ = undefined

instance Monad Box where
  return = pure
  _ >>= _ = undefined
