module U08.Student where

-- Übungsblatt 8: Monoide

newtype ComplexNumber = C (Double, Double)

instance Semigroup ComplexNumber where
  a <> b = undefined

instance Monoid ComplexNumber where
  mempty = undefined

instance Show ComplexNumber where
  show c = undefined

instance Eq ComplexNumber where
  C a == C b = a == b

op :: Int -> Int -> Int
op a b = undefined

data Triple a = Triple a a a deriving Eq

instance Show a => Show (Triple a) where
  show t = undefined

instance Functor Triple where
  fmap f t = undefined

tfst :: Triple a -> a
tfst t = undefined

tsnd :: Triple a -> a
tsnd t = undefined

ttrd :: Triple a -> a
ttrd t = undefined

x :: Num a => Triple a -> Triple a -> Triple a
x t1 t2 = undefined

scalarMult :: Num a => a -> Triple a -> Triple a
scalarMult s t = undefined
