-- a) Please define a function position x l finding the position of x in list l. Use the type Maybe a to define position.

main = do
    print(position 3 [1,2,3,4,5])
    print(drop2 3 [1,2,3,4,5])
    print(sum2 [Just 1, Nothing, Just 3, Just 4])

position x [] = Nothing
position x (h:t)
    | x == h = Just 0
    | otherwise = case position x t of
        Nothing -> Nothing
        Just n -> Just (n+1)

-- b) Please define a function drop n l eliminating the first n elements of list l. Use the type Maybe a to define drop.

drop2 n [] = Nothing
drop2 0 l = Just l
drop2 n (h:t) = drop2 (n-1) t

-- c) Please define a function sum l summing up the elements of a list with type [Maybe a].

sum2 [] = 0
sum2 (Nothing:t) = sum2 t
sum2 ((Just h):t) = h + sum2 t