-- a) Please define the following functions using unfold.

unfold f n = case f n of
    Nothing -> []
    Just (x, n2) -> x : unfold f n2

main = do
    print(copy 5 "A")
    print(range 2 7)
    print(map2 (\x -> x*x) [1,2,3,4])
    print(to_Bin 13) -- 1101
    print(list_to_tree [1,2,3,4,5])
    print(list_to_tree2 [1,2,3,4,5])

-- copy n a, that returns the list [a,...,a] of length n.

copy n a = unfold f n where
    f 0 = Nothing
    f n = Just(a, n-1)

-- range n m, that returns the list [n,n+1,...,m] for natural numbers n and m.

range n m = unfold f n where
    f x
        | x > m = Nothing
        | otherwise = Just(x, x+1)

-- map :: (a -> b) -> [a] -> [b]

map2 f l = unfold g l where
    g [] = Nothing
    g (h:t) = Just(f h, t)

-- to_Bin n transforming a natural number n into its binary representation.

to_Bin n = reverse (unfold f n) where
    f 0 = Nothing
    f n = Just(n `mod` 2, n `div` 2)

-- b) Suppose the following type of binary trees is given.

data BinTree a = Nil | Node a (BinTree a) (BinTree a) deriving (Show)

tree = Node 1 (Node 2 (Node 3 Nil Nil) (Node 4 Nil Nil)) (Node 5 Nil Nil)
--       1
--      / \
--     2   5
--    / \
--   3   4

-- Please define a function unfold for such binary trees.

unfoldBinTree f z = case f z of
    Nothing -> Nil
    Just(x, l, r) -> Node x (unfoldBinTree f l) (unfoldBinTree f r)

-- Please define a function list_to_tree l, that inserts the elements of l into a binary tree. The elements of l should be inserted in depth-first-order.

list_to_tree l = fst (build l) where
    build [] = (Nil, [])
    build(h:t) = 
        let (l, rest1) = build t
            (r, rest2) = build rest1
        in (Node h l r, rest2)

-- Can you write a function list_to_tree l, that inserts the elements of l in breadth-first-order?

list_to_tree2 l = unfoldBinTree f l where
    f [] = Nothing
    f (h:t) = let (left, right) = splitAlternating t in Just(h, left, right)

splitAlternating [] = ([], [])
splitAlternating [x] = ([x], [])
splitAlternating (x:y:t) =
    let (l,r) = splitAlternating t in(x:l, y:r)