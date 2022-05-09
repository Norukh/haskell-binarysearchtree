module BinarySearchTree
(
 T, empty, insert, fromList, toList, member, merge
) where

data T a = Leaf | Node (T a) a (T a)
    deriving (Show)

instance Eq a => Eq (T a) where
    (==) Leaf Leaf = True
    (==) (Node l1 x1 r1) (Node l2 x2 r2) = l1 == l2 && x1 == x2 && r1 == r2
    (==) _ _ = False

instance Ord a => Ord (T a) where
    -- compare
    compare Leaf Leaf = EQ
    compare (Node _ _ _) Leaf = GT
    compare Leaf (Node _ _ _) = LT
    compare (Node _ x1 _) (Node _ x2 _) = compare x1 x2   

instance Ord a => Semigroup (T a) where
    (<>) = merge

instance Ord a => Monoid (T a) where
    mappend = (<>)
    mempty = Leaf

-- >>> toList (Node (Node (Node Leaf 1 Leaf) 3 Leaf) 4 (Node (Node Leaf 5 Leaf) 10 Leaf))
-- [1,3,4,5,10]

-- >>> toList Leaf
-- []

-- >>> toList (Node (Node (Node (Node Leaf 1 Leaf) 4 Leaf) 5 Leaf) 6 Leaf)
-- [1,4,5,6]
toList :: T a -> [a]
toList Leaf = []
toList (Node Leaf x Leaf) = [x]
toList (Node l x r) = toList l ++ [x] ++ toList r

-- >>> member 4 (Node (Node (Node Leaf 1 Leaf) 3 Leaf) 4 (Node (Node Leaf 5 Leaf) 10 Leaf)) 
-- True

-- >>> member 20 (Node (Node (Node Leaf 1 Leaf) 3 Leaf) 4 (Node (Node Leaf 5 Leaf) 10 Leaf))
-- False
member :: Ord a => a -> T a -> Bool
member e Leaf = False
member e (Node l x r) | e == x = True
                      | otherwise = member e l || member e r

-- >>> empty
-- Leaf
empty :: T a
empty = Leaf

-- >>> insert 1 Leaf
-- Node Leaf 1 Leaf

-- >>> insert 5 (Node (Node Leaf 3 Leaf) 4 (Node Leaf 10 Leaf))
-- Node (Node Leaf 3 Leaf) 4 (Node (Node Leaf 5 Leaf) 10 Leaf)

-- >>> insert 1 (Node (Node Leaf 3 Leaf) 4 (Node (Node Leaf 5 Leaf) 10 Leaf)) 
-- Node (Node (Node Leaf 1 Leaf) 3 Leaf) 4 (Node (Node Leaf 5 Leaf) 10 Leaf)
insert :: Ord a => a -> T a -> T a
insert x Leaf = Node Leaf x Leaf 
insert x (Node l y r) | x < y && not (member x (Node l y r)) = Node (insert x l) y r
                      | x > y && not (member x (Node l y r)) = Node l y (insert x r)
                      | otherwise = Node l y r

-- >>> fromList [1, 4, 5, 6, 2]
-- Node (Node Leaf 1 Leaf) 2 (Node (Node (Node Leaf 4 Leaf) 5 Leaf) 6 Leaf)
fromList :: Ord a => [a] -> T a
fromList [] = Leaf
fromList xs = foldr insert Leaf xs


-- >>> merge (Node Leaf 2 Leaf) (Node (Node (Node (Node Leaf 1 Leaf) 4 Leaf) 5 Leaf) 6 Leaf)
-- Node (Node Leaf 1 Leaf) 2 (Node (Node (Node Leaf 4 Leaf) 5 Leaf) 6 Leaf)
merge :: Ord a => T a -> T a -> T a
merge x y = foldr insert x (toList y)

-- >>> remove 2 (Node (Node Leaf 1 Leaf) 2 (Node (Node (Node Leaf 4 Leaf) 5 Leaf) 6 Leaf))
-- Node (Node (Node (Node Leaf 1 Leaf) 4 Leaf) 5 Leaf) 6 Leaf
remove :: Ord a => a -> T a -> T a 
remove x y = foldr insert Leaf [n | n <- toList y, n /= x]
