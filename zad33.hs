-- a) Please define a type class Stack s.

main = do
    let sc1 = Push 1 (Push 2 (Push 3 Empty))
    print(peek sc1)
    case (pop sc1) of
        Nothing -> print("Empty")
        Just sc2 -> do
            print(peek sc2)
            let sc3 = (push 10 sc2)
            print(peek sc3)

    let sl1 = StackList [1,2,3]
    print(peek sl1)
    case (pop sl1) of
        Nothing -> print("Empty")
        Just sl2 -> do
            print(peek sl2)
            let sl3 = (push 7 sl2)
            print(peek sl3)

class Stack s where -- interface
    isEmpty :: s a -> Bool
    push :: a -> s a -> s a
    pop :: s a -> Maybe(s a)
    peek :: s a -> Maybe(a)

-- b) Please define an instance of Stack s using constructors.

data StackCon a = Empty | Push a (StackCon a)

instance Stack StackCon where
    isEmpty Empty = True
    isEmpty _ = False

    push x s = Push x s

    pop Empty = Nothing
    pop (Push x s) = Just s

    peek Empty = Nothing
    peek (Push x s) = Just x

-- c) Please define an instance of Stack s by wrapping lists.

data StackList a = StackList [a]

instance Stack StackList where
    isEmpty (StackList []) = True
    isEmpty _ = False

    push x (StackList s) = StackList (x:s)

    pop (StackList []) = Nothing
    pop (StackList (x:s)) = Just (StackList s)

    peek (StackList []) = Nothing
    peek (StackList (x:s)) = Just x 
