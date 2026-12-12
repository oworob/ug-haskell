-- Suppose the following type of binary trees is given.

data BinTree a = Nil | Node a (BinTree a) (BinTree a)

tree = Node 1 (Node 2 (Node 3 Nil Nil) Nil) (Node 4 Nil Nil)
--       1
--     2   4
--   3

-- Please define the following functions. What are the types of the functions?

main = do
    print(heightBinTree tree)
    print(sizeBinTree tree)
    print(maxBinTree tree)
    print(postBinTree tree)
    print(heightBinTree2 tree)
    print(sizeBinTree2 tree)
    print(maxBinTree2 tree)
    print(postBinTree2 tree)

-- a) heightBinTree t computing the height of tree t.

heightBinTree :: BinTree a -> Int
heightBinTree Nil = 0
heightBinTree (Node x l r) = 1 + (max (heightBinTree l) (heightBinTree r))

-- b) sizeBinTree t computing the number of nodes in tree t.

sizeBinTree :: BinTree a -> Int
sizeBinTree Nil = 0
sizeBinTree (Node x l r) = 1 + sizeBinTree(l) + sizeBinTree(r)

-- c) maxBinTree t computing the biggest element of tree t.

maxBinTree :: Ord a => BinTree a -> a
maxBinTree (Node x Nil Nil) = x
maxBinTree (Node x l Nil) = max x (maxBinTree l)
maxBinTree (Node x Nil r) = max x (maxBinTree r)
maxBinTree (Node x l r) =  max x (max (maxBinTree l) (maxBinTree r))

-- d) postBinTree t whose value is the list of t's elements in postorder.

postBinTree :: BinTree a -> [a]
postBinTree Nil = []
postBinTree (Node x l r) = (postBinTree l) ++ (postBinTree r) ++ [x]

-- Please also realize functions a) - d) using a - yet to define - function foldBinTree.

foldBinTree f s Nil = s
foldBinTree f s (Node x l r) = f x (foldBinTree f s l) (foldBinTree f s r)

heightBinTree2 = foldBinTree (\x l r -> 1 + (max l r)) 0

sizeBinTree2 = foldBinTree (\x l r -> 1 + l + r) 0

maxBinTree2 = foldBinTree (\x l r -> max x (max l r)) (-9999999) -- no option for empty tree so take a very negative starting point

postBinTree2 = foldBinTree (\x l r -> l ++ r ++ [x]) []