import Text.Printf (printf)
--TREE--


-- data LinkedList a = Tail | LNode a (LinkedList a) deriving (Show)
-- instance Functor LinkedList where
--     fmap f Tail = Tail
--     fmap f (LNode a next) = LNode (f a)(fmap f next)

-- mainL = do
--     let ll = LNode 1 $ LNode 2 $ LNode 3 $ Tail
--     let modll = fmap (*2) ll
--     putStrLn (show modll)  --LNode 2 (LNode 4 (LNode 6 Tail))

-- --Example implementation of Tree and Zipper:
-- data Direction a = L a (Tree a) | R a (Tree a)
-- type Trail a = [Direction a]
-- data Tree a = Leaf | Node a (Tree a) (Tree a) deriving (Show)
-- type Zipper a = (Tree a, Trail a)
-- x -: f = f x

-- goLeft, goRight, goUp, goRoot :: Zipper a -> Zipper a
-- goLeft (Node x l r, ts) = (l, L x r:ts)
-- goRight (Node x l r, ts) = (r, R x l:ts)

-- goUp (t, L x r:ts) = (Node x t r, ts)
-- goUp (t, R x l : ts) = (Node x l t, ts)

-- goRoot (t, []) = (t, [])
-- goRoot z = goRoot (goUp z)

-- modify :: (a -> a) -> Zipper a -> Zipper a
-- modifty f (Node x l r, ts) = (Node (f x) l r , ts)
-- modify f (Leaf, ts) = (Leaf, ts)

-- maintree = do
--     let tree = Node 1 (Node 3 (Node 7 Leaf Leaf) (Node 9 (Node 13 Leaf Leaf)Leaf)) (Node 5 (Node 10 Leaf Leaf)(Node 11 (Node 14 Leaf Leaf) Leaf))
--     --let modify the Node 9 
--     let (modifiedTree, trail) = (tree, []) -: goLeft -: goRight -: modify (100+) -: goRoot
--     putStrLn (show modifiedTree) --note that modify does not modify the original tree


--Example lab 5-1: Haskell Classes --
--Define a class named Student
class Student a where
    --3 function
    getName :: a -> String
    getProgram :: a -> String
    getYear :: a -> Int

--create a data type for a student
--store student information & print the info
data StudentInfo = StudentInfo
    {studentName :: String,
    studentProgram :: String,
    studentYear :: Int }

--create an instance fot the student class for studentInfo
instance Student StudentInfo where
    getName student = studentName student
    getProgram student = studentProgram student
    getYear student = studentYear student

mainE51 = do
    let student1 = StudentInfo "Zeeshan" "Computer Science" 3
    let student2 = StudentInfo "John" "Engineering" 2

    putStrLn "Student 1 Information: "
    putStrLn $ "Name: " ++ getName student1
    putStrLn $ "Program: " ++ getProgram student1
    putStrLn $ "Year: " ++ show (getYear student1)

    putStrLn "Student 2 Information: "
    putStrLn $ "Name: " ++ getName student2
    putStrLn $ "Program: " ++ getProgram student2
    putStrLn $ "Year: " ++ show (getYear student2)

-- Example lab 5-2: Shape type class --
class Shape a where
    area :: a -> Double
    perimeter :: a -> Double

data Rectangle = Rectangle Double Double

instance Shape Rectangle where
    area (Rectangle width height) = width * height
    perimeter (Rectangle width height) = 2 * (width+height)

data Circle = Circle Double

instance Shape Circle where
    area (Circle radius) = pi * radius * radius
    perimeter (Circle radius) = 2 * pi * radius

formatDouble5 :: Double -> String
formatDouble5 = printf "%.1f"

mainE52 = do
    let rect = Rectangle 5.0 3.0
    let circ = Circle 4.0

    putStrLn "Area and perimeter of a rectangle: "
    putStrLn $ "Area: "++ show (area rect)
    putStrLn $ "Perimeter: "++ show (perimeter rect)

    putStrLn "Area and perimeter of a circle: "
    putStrLn $ "Area: "++ formatDouble5 (area circ)
    putStrLn $ "Perimeter: "++ formatDouble5 (perimeter circ)

--Example Lab 5-3: Greet (Animal/ Person) --
--define a class named Greeter
class Greeter a where
    greet :: a -> String

--create a data type for Person
data Person = Person String

--create an instance for a person
instance Greeter Person where
    greet (Person name) = "Hello, I am " ++ name ++ "."

--create a data type for animal
data Animal = Animal String

--create instance for animal
instance Greeter Animal where
    greet (Animal species) = "Hello, I am a " ++ species ++ "."

mainE53 = do
    let person = Person "Nick"
    let animal = Animal "Pig"

    putStrLn $ greet person
    putStrLn $ greet animal

--Example Lab 5-4: Deriving Instance --
data Person54 = Person54 {name ::String, age :: Int} deriving (Eq, Show)
    --Show: convert a value of data type -> string

alice :: Person54
alice = Person54 "Alice" 25

aliceStr :: String
aliceStr = show alice

mainE54 = do
    putStrLn aliceStr

    let person1 = Person54 "Zeeshan" 40
    let person2 = Person54 "John" 30    
    let person3 = Person54 "John" 30

    putStrLn $ "Are person1 and person2 equal? " ++ show (person1 == person2)
    putStrLn $ "Are person2 and person3 equal? " ++ show (person2 == person3)
    putStrLn $ "Person1: " ++ show person1
    putStrLn $ "Person2: " ++ show person2    
    putStrLn $ "Person3: " ++ show person3


-- Example Lab 5-5: Enum instance for enumeration Type
data Day = Monday | Tuesday | Wednesday | Thursday | Friday | Saturday | Sunday deriving (Enum, Show)

mainE55 = do
    let days = [Monday .. Sunday]
    putStrLn "Days of the week: "
    mapM_ putStrLn $ zipWith (\d n -> show n ++ ":" ++ show d ) days [1..]

--Q51: Expression Folding and Evaluation (Abstract Syntax Tree)--
--Define the Expr data type
data Expr = Val Int | Add Expr Expr | Sub Expr Expr deriving Show

--Define the fold fucntion for Expr
foldExpr :: (Int -> a) -> (a -> a -> a) -> (a -> a -> a) -> Expr -> a
foldExpr fVal fAdd fSub expr = case expr of
    Val n -> fVal n
    Add e1 e2 -> fAdd (foldExpr fVal fAdd fSub e1) (foldExpr fVal fAdd fSub e2)
    Sub e1 e2 -> fSub (foldExpr fVal fAdd fSub e1) (foldExpr fVal fAdd fSub e2)

--implement eval function using fold function
eval ::Expr -> Int
eval expr = foldExpr id (+) (-) expr
--e `eval` function uses the `foldExpr` function to evaluate the expression
--`id` function used `Val` conrtructor to exteact the integer value

--implement the `size` function using fold function:
size :: Expr -> Int
size expr = foldExpr (const 1) (+) (+) expr
--`size` uses the `foldExpr` -> calculate the size of the expression

main51 = do
    let exampleExpr = Add (Val 1) (Sub (Val 3) (Val 2))

    putStrLn "Expression: "
    print exampleExpr

    putStrLn "Evaluation Result: "
    print $ eval exampleExpr

    putStrLn "Size of AST; "
    print $ size exampleExpr

--Q52:  Functor Instances for Pair and Fun --
data Pair a b = P (a,b) deriving (Show)

--Functor f where (is a class)
instance Functor (Pair a) where
    fmap f (P(x,y)) = P(x, f y)
    --to use this function, need to strictly specift the data type
test_fmap_Pair = fmap (\x -> x+1) (P(1,2) :: Pair Int Int)
                --output: (1,3)

data Fun a b = F (a -> b)
--represent a function from a -> b
instance Functor (Fun a) where
    --fmap :: (b -> c) (Fun a b) -> (Fun a c)
    --because g here is a function (a -> b), we call f.g which means call g first then f
    fmap f (F g) = F (f.g)

test_f1 = F(\x -> x+1)
test_f2 = fmap (\x -> x*2) test_f1
test_f3 (F func) num = func num
test_fresult = test_f3 test_f2 3 --returns 8 as +1 first, then *2

--data Fun a b = F (a -> b)
--instance Functor (Fun b) where
    --fmap :: (a->c) -> Fun a b -> Fun c b
    --fmap f (F g) = F (\x :: c -> ???)
    --Need to produce a value of type b, could do
        --this is using if we had a value of type a, but need an 'inverse'' to f to do this

-- Your existing code for Pair and Fun types

-- Test functions
testPair :: IO ()
testPair = do
    let pair = P (1, "Hello")
    let transformedPair = fmap (\x -> x ++ " World") pair
    putStrLn $ "Original Pair: " ++ show pair
    putStrLn $ "Transformed Pair: " ++ show transformedPair

testFun :: IO ()
testFun = do
    let fun = F (\x -> x + 1)
    let transformedFun = fmap (* 2) fun
    putStrLn $ "Original Fun result: " ++ show (test_f3 fun 3)
    putStrLn $ "Transformed Fun result: " ++ show (test_f3 transformedFun 3)

main52 :: IO ()
main52 = do
    putStrLn "Testing Pair Functor instance:"
    testPair

    putStrLn "\nTesting Fun Functor instance:"
    testFun

--Q53: Tree Zipper --
data LTree a = LLeaf a | LNode (LTree a) (LTree a) deriving Show
data Direction a = L (LTree a) | R (LTree a)
type Trail a = [Direction a]
type Zipper a = (LTree a, Trail a)

x -: f = f x
goLeft (LNode l r,ts)=(l,L r:ts) 
goLeft _ = error "Invalid path in tree" 
goRight (LNode l r, ts) = (r, R l : ts) 
goRight _ = error "Invalid path in tree" 
goUp (t,L r:ts)=(LNode t r,ts) 
goUp (t,R l:ts)=(LNode l t,ts) 
goUp _ = error "Invalid path in tree"

increment :: (Num a) => Zipper a -> Zipper a
increment ((LLeaf x), ts) = ((LLeaf (x+100)), ts)

goLeftMost :: Zipper a -> Zipper a
goLeftMost (LLeaf a, ts) = (LLeaf a, ts)
goLeftMost z@((LNode l r), ts) = goLeftMost $ goLeft z

goRightMost :: Zipper a -> Zipper a
goRightMost (LLeaf a, ts) = (LLeaf a, ts)
goRightMost z@((LNode l r), ts) = goRightMost $ goRight z

goRoot :: Zipper a -> Zipper a
goRoot (t,[]) = (t,[])
goRoot z = goRoot (goUp z)

incLRMost :: (Num a) => LTree a -> LTree a
incLRMost (LLeaf a) = (LLeaf a)
incLRMost tree =
 fst ( (tree,[]) -: goLeftMost -: increment -: goRoot
                 -: goRightMost -: increment -: goRoot)
test_tree = (LNode (LNode (LLeaf 3) (LLeaf 6)) (LNode (LLeaf 9) (LLeaf 13)))
test_tree_mod = incLRMost test_tree

main53 :: IO ()
main53 = do
    let testTree = LNode (LNode (LLeaf 3) (LLeaf 6)) (LNode (LLeaf 9) (LLeaf 13))
    putStrLn "Original Tree:"
    print testTree

    let modifiedTree = incLRMost testTree
    putStrLn "\nModified Tree (after incrementing leftmost and rightmost):"
    print modifiedTree