module U09.Student where

-- Übungsblatt 9: Binärbäume

data BinTree a = Empty | Node a (BinTree a) (BinTree a) deriving (Show, Eq)

leaf :: a -> BinTree a
leaf x = Node x Empty Empty

leaves :: Num a => BinTree b -> a
leaves t = undefined

search :: Ord a => a -> BinTree a -> Bool
search e t = undefined

expand :: Ord a => a -> BinTree a -> BinTree a
expand e t = undefined

findMin :: Ord a => BinTree a -> Maybe a
findMin t = undefined

findMax :: Ord a => BinTree a -> Maybe a
findMax t = undefined

isBST :: Ord a => BinTree a -> Bool
isBST t = undefined

data UnOp  = Negate                             deriving (Show, Eq)
data BinOp = Plus | Minus | Times | Division    deriving (Show, Eq)
data Term a = C a
            | BinTerm BinOp (Term a) (Term a)
            | UnTerm  UnOp  (Term a)
            deriving (Show, Eq)

eval :: Integral a => Term a -> a
eval t = undefined

simplify :: Term a -> Term a
simplify t = undefined
