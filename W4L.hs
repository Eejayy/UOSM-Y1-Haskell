type Pair a b = (a,b)
type MyFunctor f a = f a


coordinate :: Pair Int Int
coordinate = (1,2)

nameAndAge :: Pair String Int
nameAndAge = ("Alice",28)

type Pos = (Int, Int)
origin :: Pos
origin = (0,0)

moveLeftward :: Pos -> Pos
moveLeftward (x,y) = (x-1, y)

listFunctor :: MyFunctor[] Int
listFunctor = [1,2,3,4,5]

maybeFunctor :: MyFunctor Maybe String
maybeFunctor = Just "Hello, Haskell!!" 
--That declaration defines a type, Maybe a, which is parameterized by a type variable a, which just means that you can use it with any type in place of a.

eitherFunctor :: MyFunctor (Either String) Int
eitherFunctor = Right 42

data Tree a  = Leaf a | Branch (Tree a) (Tree a)

intTree :: Tree Int
intTree = Branch (Leaf 1)(Branch (Leaf 2) (Leaf 3))

stringTree :: Tree String
stringTree = Leaf "Haskell"

-- Function to display values in a tree
displayTree :: Show a => Tree a -> String
displayTree (Leaf x) = show x
displayTree (Branch left right) = "(" ++ displayTree left ++ " | " ++ displayTree right ++ ")"
--a way to convert values of a type into human-readable strings.
-- Example usage
main :: IO ()
main = do
  putStrLn "Integer Tree:"
  putStrLn (displayTree intTree)

  putStrLn "\nString Tree:"
  putStrLn (displayTree stringTree)
