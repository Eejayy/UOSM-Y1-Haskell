type Variable = String
data Term = Var Variable | Abs Variable Term | App Term Term
--Abs: abstraction

instance Show Term where
    show (Var v) = v
    show (Abs v body) = "(\\" ++ v ++ "->" ++ show body ++ ")"
    -- "\x" -> (x y)
    -- v = x
    show (App t1 t2) = "(" ++ show t1 ++ " " ++ show t2 ++ ")"
    -- (x y)

--alpha reduction
alphaReduction :: Term -> Variable -> Variable -> Term
alphaReduction (Var v) old new = if v==old then Var new else Var v
--(/x x)(/x x) change to (/x x)(/y y)
alphaReduction (Abs v body) old new = 
    if v==old then Abs new (alphaReduction body old new)
    else Abs v (alphaReduction body old new)
alphaReduction (App t1 t2) old new =
    App(alphaReduction t1 old new)(alphaReduction t2 old new)

--Main function
main :: IO()
main = do
    let term = Abs "x" (App (Var "x") (Var "y"))
    let newTerm = alphaReduction term "y" "z"
    putStrLn $ "Original Term: " ++ show term 
    putStrLn $ "New Term: " ++ show newTerm