-- Please define types BinTree a and Set a as instances of type classes Show, Eq, and Ord.

data Set a = Set [a]

instance Show a => Show (Set a) where show (Set s) = "Set " ++ show s

instance Eq a => Eq (Set a) where Set s1 == Set s2 = all (`elem` s2) s1 && all (`elem` s1) s2

instance (Eq a, Ord a) => Ord (Set a) where 
    Set s1 < Set s2 = all (`elem` s2) s1 && not (all (`elem` s1) s2)

set1 = Set [1,2,3]
set2 = Set [3,2,1,4]

data BinTree a = Nil | Node a (BinTree a) (BinTree a)

tree1 = Node 1 (Node 2 (Node 3 Nil Nil) (Node 4 Nil Nil)) (Node 5 Nil Nil)
tree2 = Node 5 (Node 4 (Node 3 Nil Nil) (Node 2 Nil Nil)) (Node 1 Nil Nil)

instance Show a => Show (BinTree a) where
    show Nil = "Nil"
    show (Node x l r) = "Node " ++ show x ++ " (" ++ show l ++ ") (" ++ show r ++ ")"

instance Eq a => Eq (BinTree a) where
    Nil == Nil = True
    Node x l1 r1 == Node y l2 r2 = x == y && l1 == l2 && r1 == r2
    _ == _ = False

instance Ord a => Ord (BinTree a) where
    compare Nil Nil = EQ
    compare Nil _ = LT
    compare _ Nil = GT
    compare (Node x l1 r1) (Node y l2 r2) = compare (x, l1, r1) (y, l2, r2)

main = do
    print(set1)
    print(set1 == set2)
    print(set1 < set2)
    print(tree1)
    print(tree1 == tree2)
    print(tree1 < tree2)