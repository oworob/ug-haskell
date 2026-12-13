-- Please define trees with sets (from ex. 28) attached to its nodes and functions

type Set a = [a]

member :: Eq a => a -> Set a -> Bool
member n [] = False
member n (h:t)
    | n == h = True
    | otherwise = member n t

delete :: Eq a => Set a -> a -> Set a
delete [] x = []
delete (h:t) x
    | h == x = t
    | otherwise = h : delete t x

union :: Eq a => Set a -> Set a -> Set a
union s [] = s
union s (h:t)
    | member h s = union s t
    | otherwise = union (h:s) t

data Tree a = Node (Set a) [Tree a] deriving (Show)

tree = Node [1,2] [Node [2,3] [Node [3,4] []], Node [4,5] [], Node [5,6] []]

main = do
    print(deleteTree 2 tree)
    print(unionTree tree)
    print(allTree 2 tree)

-- a) deleteTree x t eliminating a given element x from all of t's lists.

deleteTree x (Node s trees) = Node (delete s x) (map (deleteTree x) trees)

-- b) unionTree t giving a list of all elements in t.

unionTree (Node s trees) = unionForest s trees
unionForest s [] = s
unionForest s (h:t) = unionForest (union s (unionTree h)) t

-- c) allTree x t checking whether element x appears in all of t's.

allTree x (Node s []) = member x s
allTree x (Node s (h:t)) = member x s && allTree x h && allForest x t

allForest x [] = True
allForest x (h:t) = allTree x h && allForest x t
