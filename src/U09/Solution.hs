module U09.Solution where

data BinTree a = Empty | Node a (BinTree a) (BinTree a) deriving (Show, Eq)

leaf :: a -> BinTree a
leaf x = Node x Empty Empty

instance Foldable BinTree where
  foldMap _ Empty        = mempty
  foldMap f (Node v l r) = f v <> foldMap f l <> foldMap f r

leaves :: Num a => BinTree b -> a
leaves Empty                = 0
leaves (Node _ Empty Empty) = 1
leaves (Node _ l r)         = leaves l + leaves r

search :: Ord a => a -> BinTree a -> Bool
search _ Empty = False
search e (Node v l r) | e < v     = search e l
                      | e > v     = search e r
                      | otherwise = True

expand :: Ord a => a -> BinTree a -> BinTree a
expand e Empty = Node e Empty Empty
expand e (Node v l r) | e > v     = Node v l (expand e r)
                      | e < v     = Node v (expand e l) r
                      | otherwise = Node v l r

findMin :: Ord a => BinTree a -> Maybe a
findMin Empty            = Nothing
findMin (Node v Empty _) = Just v
findMin (Node _ l _)     = findMin l

findMax :: Ord a => BinTree a -> Maybe a
findMax Empty            = Nothing
findMax (Node v _ Empty) = Just v
findMax (Node _ _ r)     = findMax r

isBST :: Ord a => BinTree a -> Bool
isBST = go . inOrder
  where inOrder Empty        = []
        inOrder (Node v l r) = inOrder l ++ [v] ++ inOrder r
        go (v1:v2:vs) = v1 < v2 && go (v2:vs)
        go _          = True

data UnOp  = Negate                             deriving (Show, Eq)
data BinOp = Plus | Minus | Times | Division    deriving (Show, Eq)
data Term a = C a
            | BinTerm BinOp (Term a) (Term a)
            | UnTerm  UnOp  (Term a)
            deriving (Show, Eq)

eval :: Integral a => Term a -> a
eval (C v) = v
eval (BinTerm Plus     t1 t2) = eval t1 + eval t2
eval (BinTerm Minus    t1 t2) = eval t1 - eval t2
eval (BinTerm Times    t1 t2) = eval t1 * eval t2
eval (BinTerm Division t1 t2) = eval t1 `div` eval t2
eval (UnTerm  Negate   t)     = -(eval t)

simplify :: Term a -> Term a
simplify (UnTerm Negate (UnTerm Negate t))        = simplify t
simplify (BinTerm Plus  t1 (UnTerm Negate t2))    = simplify $ BinTerm Minus t1 t2
simplify (BinTerm Minus t1 (UnTerm Negate t2))    = simplify $ BinTerm Plus  t1 t2
simplify (BinTerm op t1 t2)                       = BinTerm op (simplify t1) (simplify t2)
simplify (UnTerm op t)                            = UnTerm op (simplify t)
simplify (C v)                                    = C v
