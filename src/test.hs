import qualified BinarySearchTree as Set (T, empty, insert, fromList, toList) 

t1 :: Set.T Integer
t1 = Set.insert 1 (Set.insert 2 Set.empty)

t2 :: Set.T Integer
t2 = Set.fromList [2,3,1]

