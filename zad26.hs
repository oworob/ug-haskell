-- Suppose the following type of binary trees is given.

data BinTree a = Nil | Node a (BinTree a) (BinTree a)

tree = Node 1 (Node 2 (Node 3 Nil Nil) (Node 4 Nil Nil)) (Node 5 Nil Nil)
--       1
--      / \
--     2   5
--    / \
--   3   4

-- Paths in binary trees (starting from the root) can be described by sequences of "l" (left) and "r" (right).
-- The empty sequence then describes the root element. Please define a type Path for binary trees.

data Dir = L | R deriving (Show)
type Path = [Dir]

main = do
    print(value [L,R] tree)
    print(search 4 tree)

-- Please define a function value p t that returns the element of tree t at the position described by path p.
-- If path p does not exist in tree y, value returns Nothing.

value p Nil = Nothing
value [] (Node x l r) = Just x
value (L:t) (Node x l r) =  value t l
value (R:t) (Node x l r) = value t r

-- Please define a function search x t that returns a path in tree p to element x.
-- If element x does not occur in tree p, search returns Nothing.

search x Nil = Nothing
search x (Node h l r)
    | x == h = Just []
    | otherwise = case search x l of
        Nothing -> case search x r of
            Nothing -> Nothing
            Just p -> Just (R:p)
        Just p -> Just (L:p)