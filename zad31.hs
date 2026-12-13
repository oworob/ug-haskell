-- Suppose the following type of Boolean expressions is given.

data BoolExpr = Value Bool | And BoolExpr BoolExpr | Not BoolExpr

main = do
    print(eval (And (And (Not (Value False)) (Value True)) (Value True)))
    print(eval2 (And (And (Not (Value False)) (Value True)) (Value True)))

-- a) What is the representation of (¬ False ∧ True) ∧ True ?

-- And (And (Not (Value False)) (Value True)) (Value True)

-- b) Please define a function eval :: BoolExpr -> Bool evaluating Boolean expressions.

eval :: BoolExpr -> Bool
eval (Value v) = v
eval (And v1 v2) = (eval v1) && (eval v2)
eval (Not v) = not (eval v)

-- c) Please define a function foldBoolExpr for compressing Boolean expressions. What is the type of foldBoolExpr?

foldBoolExpr :: (Bool -> a) -> (a -> a -> a) -> (a -> a) -> BoolExpr -> a
foldBoolExpr fValue fAnd fNot (Value v) = fValue v
foldBoolExpr fValue fAnd fNot (And v1 v2) = fAnd (foldBoolExpr fValue fAnd fNot v1) (foldBoolExpr fValue fAnd fNot v2)
foldBoolExpr fValue fAnd fNot (Not v) = fNot (foldBoolExpr fValue fAnd fNot v)

-- d) Please define function eval using foldBoolExpr.

eval2 = foldBoolExpr id (&&) not