module U08.Solution where

newtype ComplexNumber = C (Double, Double)

instance Semigroup ComplexNumber where
  (C (r1, i1)) <> (C (r2, i2)) = C (r1*r2 - i1*i2, r1*i2 + i1*r2)

instance Monoid ComplexNumber where
  mempty = C (1, 0)

instance Show ComplexNumber where
  show (C (r, i)) = show r ++ signChar ++ show (abs i) ++ "i"
    where signChar = if i < 0 then " - " else " + "

instance Eq ComplexNumber where
  C a == C b = a == b

newtype RGB = RGB (Integer, Integer, Integer) deriving (Show, Eq)

instance Semigroup RGB where
  (RGB (r1, g1, b1)) <> (RGB (r2, g2, b2)) =
    RGB (min (r1 + r2) 255, min (g1 + g2) 255, min (b1 + b2) 255)

instance Monoid RGB where
  mempty = RGB (0, 0, 0)

op :: Int -> Int -> Int
op 0 0 = 1
op 0 1 = 0
op 1 0 = 0
op 1 1 = 1
op _ _ = error "op undefined outside {0,1}"

data Triple a = Triple a a a deriving Eq

instance Show a => Show (Triple a) where
  show (Triple x y z) = "<" ++ show x ++ ", " ++ show y ++ ", " ++ show z ++ ">"

instance Functor Triple where
  fmap f (Triple x y z) = Triple (f x) (f y) (f z)

tfst :: Triple a -> a
tfst (Triple x _ _) = x

tsnd :: Triple a -> a
tsnd (Triple _ y _) = y

ttrd :: Triple a -> a
ttrd (Triple _ _ z) = z

x :: Num a => Triple a -> Triple a -> Triple a
x (Triple a b c) (Triple d e f) = Triple (b*f - c*e) (c*d - a*f) (a*e - b*d)

scalarMult :: Num a => a -> Triple a -> Triple a
scalarMult = fmap . (*)
