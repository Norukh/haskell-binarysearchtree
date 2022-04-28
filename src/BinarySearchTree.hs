module BinarySearchTree
(
 T, empty, insert, fromList, toList, member, merge
) where
import Data.List.NonEmpty (xor)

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

toList :: T a -> [a]
toList Leaf = []
toList (Node Leaf x Leaf) = [x]
toList (Node l x r) = toList l ++ [x] ++ toList r

member :: Ord a => a -> T a -> Bool
member e Leaf = False
member e (Node l x r) | e == x = True
                      | otherwise = member e l || member e r

empty :: T a
empty = Leaf

insert :: Ord a => a -> T a -> T a
insert x Leaf = Node Leaf x Leaf 
insert x (Node l y r) | x < y && not (member x (Node l y r)) = Node (insert x l) y r
                      | x > y && not (member x (Node l y r)) = Node l y (insert x r)
                      | otherwise = Node l y r

fromList :: Ord a => [a] -> T a
fromList [] = Leaf
fromList xs = foldr insert Leaf xs

merge :: Ord a => T a -> T a -> T a
merge x y = foldr insert x (toList y)