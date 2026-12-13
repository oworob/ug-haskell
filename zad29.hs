-- Suppose the following type of trees (with an arbritray number of sons for each node) is given.

data Tree a = Node a [Tree a]

tree = Node 1 [Node 2 [Node 3 []], Node 4 [], Node 5 []]
--      1
--    / | \
--   2  4  5
--   |
--   3   

-- Please define the following functions.

main = do
    print(sizeTree tree)
    print(sumTree tree)
    print(preTree tree)
    print(sizeTree2 tree)
    print(sumTree2 tree)
    print(preTree2 tree)

-- a) sizeTree t computing the number of nodes in tree t.

sizeTree (Node x []) = 1
sizeTree (Node x (h:t)) = 1 + (sizeTree h) + (sizeForest t)

sizeForest [] = 0
sizeForest (h:t) = (sizeTree h) + (sizeForest t)

-- b) sumTree t summing up all elements of tree t.

sumTree (Node x []) = x
sumTree (Node x (h:t)) = x + (sumTree h) + (sumForest t)

sumForest [] = 0
sumForest (h:t) = (sumTree h) + (sumForest t)

-- c) preTree t whose value is the list of t's elements in preorder.

preTree (Node x []) = [x]
preTree (Node x (h:t)) = [x] ++ (preTree h) ++ (preForest t)

preForest [] = []
preForest (h:t) = (preTree h) ++ (preForest t)

-- Please also realize functions a) - c) using a - yet to define - function foldTree.

foldTree f (Node x trees) = f x (map (foldTree f) trees)

sizeTree2 = foldTree (\x sizes -> 1 + sum sizes)

sumTree2 = foldTree (\x sums -> x + sum sums)

preTree2 = foldTree (\x lists -> [x] ++ concat lists)