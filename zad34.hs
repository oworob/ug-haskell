-- There have already been defined functions map i fold for lists and other types.
-- Please overload these functions using type classes. Please also define functions map and fold for sets defined in exercise 28.

data Set a = Set [a] deriving (Show)

main = do
    let l = [1,2,3]
    print(map1 (\x -> (x*2)) l)
    print(fold1 (\a b -> a + b) 0 l)
    let s = Set [4,5,6]
    print(map1 (\x -> (x*2)) s)
    print(fold1 (\a b -> a + b) 0 s)

class Mappable t where
    map1 :: (a -> b) -> t a -> t b

instance Mappable [] where
    map1 f [] = []
    map1 f (x:xs) = (f x):(map1 f xs)

instance Mappable Set where
    map1 f (Set []) = Set []
    map1 f (Set (x:xs)) = Set ((f x):(map1 f xs))

class Foldable1 t where
    fold1 :: (a -> b -> b) -> b -> t a -> b

instance Foldable1 [] where
    fold1 f e [] = e
    fold1 f e (x:xs) = f x (fold1 f e xs)

instance Foldable1 Set where
    fold1 f e (Set []) = e
    fold1 f e (Set (x:xs)) = f x (fold1 f e (Set xs))