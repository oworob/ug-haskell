-- Please define a type Set a with functions member, subset, union, intersection, and delete.

type Set a = [a]

main = do
    print(member 4 [1,2,3,4,5])
    print(subset [1,6] [1,2,3,4,5])
    print(union [1,3,5] [1,2,3,4])
    print(intersection [1,2,3] [3,4,5])
    print(delete [1,2,3,4] 2)

member :: Eq a => a -> Set a -> Bool
member n [] = False
member n (h:t)
    | n == h = True
    | otherwise = member n t

subset :: Eq a => Set a -> Set a -> Bool
subset [] s2 = True
subset (h:t) s2 = (member h s2) && (subset t s2)

union :: Eq a => Set a -> Set a -> Set a
union s [] = s
union s (h:t)
    | member h s = union s t
    | otherwise = union (h:s) t

intersection :: Eq a => Set a -> Set a -> Set a
intersection [] s = []
intersection (h:t) s
    | member h s = h : (intersection t s)
    | otherwise = intersection t s

delete :: Eq a => Set a -> a -> Set a
delete [] x = []
delete (h:t) x
    | h == x = t
    | otherwise = h : delete t x