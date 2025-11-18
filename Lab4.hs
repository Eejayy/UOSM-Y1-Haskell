import Data.Char
import Data.List
import Text.Printf (printf)

--LAB 4 --

mainE41 :: IO()
mainE41 = do
    let db = doubleList [1,2,3,4,5]
    putStrLn $ "Hello, what is your name?" ++ show db
    --Use 'show' to convert the list to string

mymap :: (a -> b) -> [a] -> [b]
mymap f [] = []
mymap f (x:xs) = f x : mymap f xs

doubleList xs = mymap (2*) xs
squareList xs= mymap (^2) xs
negateList xs = mymap (0-) xs



--Define a binary function for addition
add :: Int -> Int -> Int
add x y = x + y

--Using foldl to find the sum of a list of number
sumOfList :: [Int] -> Int
sumOfList numbers = foldl add 0 numbers

mainE42 :: IO()
mainE42 = do
    let numbers = [1,2,3,4,5]
    let total = sumOfList numbers
    print total --Output: 15



mainE43 :: IO()
mainE43= do
    print $ mysum [1,2,3,4,5]
    print $ mysum [1.1, 2.2, 3.3, 4.4, 5.5]
    putStrLn $ "Cast in Double " ++ (show (mysum [1,2,3,4,5] :: Double))
    putStrLn $ "Cast in Integer " ++ (show (mysum [1,2,3,4,5] :: Integer))
    putStrLn (show (mysum [1,2,3,4,5] :: Int))
    putStrLn (show (mysum [1,2,3,4,5] :: Float))

mysum :: Num a => [a] -> a
mysum = foldr (+) 0


mainE44 :: IO()
mainE44 =do
    print $ mproduct [1,2,3,4,5]

mproduct :: Num a => [a] -> a
--Input a list but return a value
mproduct = foldr (*) 1

--Type Synonym--
--T1--
type Point = (Int, Int)
--Usage:
origin :: Point
origin = (0,0)

movePoint :: Point -> Int -> Int -> Point
movePoint (x,y) dx dy = (x+dx, y+dy)

--T2--
--type synonym
type Predicate a = a -> Bool
--Usage:
isEven :: Predicate Int
isEven x = x `mod` 2 ==0
--takes a value -> return boolean result

--T3--
--type synonym
type Email = String
type PhoneNumber = String
data Contact = Person Email | Business PhoneNumber

--Usage:
aliceContact :: Contact
aliceContact = Person "alice@example.com"

bobContact :: Contact
bobContact = Business "555-123-4567"

--Parameterised type synonym --
--T1-
type Pair a b = (a, b)

coordinate :: Pair Int Int
coordinate = (3,4)

nameAndAge :: Pair String Int
nameAndAge = ("Alice", 28)

--T2--
type MyFunctor f a = f a

listFunctor :: MyFunctor [] Int
listFunctor = [1,2,3,4,5]

maybeFunctor :: MyFunctor Maybe String
maybeFunctor = Just "Hello, Haskell!"

eitherFunctor :: MyFunctor (Either String) Int
eitherFunctor = Right 42

--T3--
data Tree a = Leaf a | Branch (Tree a) (Tree a)

intTree :: Tree Int
intTree = Branch (Leaf 1) (Branch (Leaf 2) (Leaf 3))

stringTree :: Tree String
stringTree = Leaf "Haskell"

--newType: create a distinct type--
newtype Celsius = Celsius Double deriving Show
newtype Fahrenheit = Fahrenheit Double deriving Show
toFahrenheit :: Celsius -> Fahrenheit
toFahrenheit (Celsius c) = Fahrenheit ((c*9/5)+32)

--NEW Type--
--T1--
mainNT :: IO()
mainNT = do
    let celsiusValue = Celsius 4.5
    let fahrenheitValue = toFahrenheit celsiusValue
    putStrLn $ "Celsius: "++ show celsiusValue
    putStrLn $ "Fahrenheit: " ++ show fahrenheitValue

---- Recursive Type ----
--T1: LIST: Recursive Type List (RTL)--
data List a = Nil | Cons a (List a) deriving Show
--can be empty 'Nil' or consist a value followed by another List

sampleList :: List Int
sampleList = Cons 1 (Cons 2 (Cons 3 Nil))
mainRTL :: IO()
mainRTL = do
    print sampleList
    --list has 1,2,3 values

--T2: TREE : Recursive Type Tree (RTT)--
data Tree1 a = Leaf1 a | Node (Tree1 a) a (Tree1 a) deriving Show

sampleTree :: Tree1 Int
sampleTree = Node (Leaf1 1) 2 (Node (Leaf1 3) 4 (Leaf1 5))

mainRTT :: IO()
mainRTT = do
    print sampleTree

--Q41 using map, filter & foldr--

--A. decide if all element of a list satisfy a predicate -- 
allM :: (a -> Bool) -> [a] -> Bool
    --p is function, that will take a and turn into boolean
allM p = foldr (&&) True . map p
    -- Result of map isEven numbers:
    -- [True, True, True, True, True]

--B. Decide if any element of a list satisfies a predicate--
anyM :: (a -> Bool) -> [a] -> Bool
anyM p = foldr (||) False . map p

--c. Select the initial elements from a list while they satisfy a predicate--
takeWhile' :: (a -> Bool) -> [a] -> [a]
takeWhile' p = foldr (consIfPred) []
    where consIfPred x xs = if p x then x : xs else []
    --consing (constructing a list by adding an element to the front) 放进list里
    --take elements from the list numbers while the condition x < 5 holds true.

--d. Remove the initial elements from a list while they satisfy a predicate--
dropWhile' :: (a -> Bool) -> [a] -> [a]
dropWhile' f (x:xs)
    | f x = dropWhile' f xs
    |otherwise = x : xs
-- dropWhile' p xs = (foldr (dropFuns)id xs)xs
--     where dropFuns x fs = if p x then fs . tail else id

main41 :: IO()
main41 = do
    putStrLn $ "Even : " ++ show (allM even [1,2,3,4,5,6])
    putStrLn $ "ODD : " ++ show (allM odd [1,2,3,4,5,6])
    putStrLn $ "Consp: " ++ show (takeWhile' (\x -> x<5) [1,2,3,4,5,6,7,8,9])
    putStrLn $ "Drop: " ++ show (dropWhile' (\x -> x<5) [1,2,3,4,5,6,7,8,9])

-- Using foldr to sum a list of numbers
sumList :: [Int] -> Int
sumList = foldr (+) 0

mainE :: IO ()
mainE = do
    let numbers = [1, 2, 3, 4, 5]
        result = sumList numbers
    putStrLn $ "The sum is: " ++ show result

--Q42: Decimal List to Integer Conversion --
dec2Int :: [Int] -> Int
dec2Int = foldl (\acc digit -> acc*10 + digit) 0
-- [1,2,3,4] -> 1234

dec2Int' :: [Int] -> Int
dec2Int' = foldr (\digit acc -> acc*10 + digit ) 0
-- [1,2,3,4] -> 4321

main42 = do
    print (dec2Int [1,2,3,4,5]) -- Output: 12345
    print (dec2Int [10,2,9,30,2,4]) -- Output: 1032024
    -- 4+20+3000+9000+20000+10000000 = 1032024
    print (dec2Int [4,5,6,7,80,9]) -- Output:457509 

--Q43: list generating pattern --
unfold p h t x
    | p x = []
    | otherwise = h x : unfold p h t (t x)
    -- p predicates: determines termination condition
    --argument h: how to insert the next element into the list
    --t: how to process the remainder

main43 = do
    print (unfold (\x -> x >=10) (\x -> x*2) (\x -> x+1) 1 )
    -- R1 | 1<10 | 1*2=2  | 1+1=2 | []++[2] =[2]
    -- R2 | 2<10 | 2*2=4  | 2+1=3 | [2]++[4] =[2,4]
    -- R3 | 3<10 | 3*2=6  | 3+1=4 | [2,4]++[6] =[2,4,6]
    -- R4 | 4<10 | 4*2=8  | 4+1=5 | [2,4,6]++[8] =[2,4,6,8]
    -- R5 | 5<10 | 5*2=10 | 5+1=6 | [2,4,6,8]++[10] =[2,4,6,8,10]
    -- R6 | 6<10 | 6*2=12 | 6+1=7 | [2,4,6,8,10]++[12] =[2,4,6,8,10,12]
    -- R7 | 7<10 | 7*2=14 | 7+1=8 | [2,4,6,8,10,12]++[14] =[2,4,6,8,10,12,14]
    -- R8 | 8<10 | 8*2=16 | 8+1=9 | [2,4,6,8,10,12,14]++[16] =[2,4,6,8,10,12,14,16]
    -- R9 | 9<10 | 9*2=18 | 9+1=10| [2,4,6,8,10,12,14,16]++[18] =[2,4,6,8,10,12,14,16,18]
    -- R10| 10<10| terminate

    let int2bin = unfold (==0) (`mod` 2) (`div` 2) 12
    print (int2bin)
    -- R1 | 12!=0 | 12m2=0  | 12/2=6 | []++[0] =[0]
    -- R2 | 6!=0  | 6m2=0   | 6/2=3  | [0]++[0] =[0,0]
    -- R3 | 3!=0  | 3m2=1   | 3/2=1  | [0,0]++[1] =[0,0,1]
    -- R4 | 1!=0  | 1m2=1   | 1/2=0  | [0,0,1]++[1] =[0,0,1,1]
    -- R5 | 0==0  | terminate

    let chop = unfold (null) (take 8) (drop 8) "abcdedfhijklmnopqrst"
    print (chop)
    -- R1 | 8th elem is not null | "abcdedfh" | "ijklmnopqrst" | []++["abcdedfh"] =["abcdedfh"]
    -- R2 | 8th elem is not null | "ijklmnop" | "qrst"         | ["abcdedfh"]++["ijklmnop"] =["abcdedfh","ijklmnop"]
    -- R3 | 8th elem is null     | terminate  | ["abcdedfh","ijklmnop","qrst"]

    let map' = unfold (null) (head) (tail) [['1','2','3'], ['4','5','6'], ['7','8','9']]
    print (map')
    -- R1 | first arr is not null | ['1','2','3'] | [['4','5','6'],['7','8','9']] | []++["123"] =["123"]
    -- R2 | first arr is not null | ['4','5','6'] | [['7','8','9']]               | ["123"]++["456"] =["123","456"]
    -- R3 | first arr is not null | ['7','8','8'] | []                            | ["123","456"]++["789"] =["123","456","789"]
    -- R4 | first arr is null     | terminate

--Q44: map alternative function--
altMap :: (a->b) -> (a->b) -> [a] -> [b]
altMap p q [] = []
altMap p q [x] = [p x]
-- altMap p q (x:xs) = p x : altMap q p xs
altMap p q (x:y:xs) = (p x) : (q y) : (altMap p q xs)

main44 = do
    print (altMap (+10) (+100) [0,1,2,3,4,5])
    --R1 | 0+10=10 | 1+100=101| [2,3,4] | [10,101,2,3,4]
    --R2 | 2+10=12 | 3+100=103 | [4]    | [10,101,12,103,4]
    --R3 | 4+10=14 |                    | [10,101,12,103,14]

--Q45: Temperature Converter --
newtype Celsius' = Celsius' Double deriving Show
newtype Fahrenheit' = Fahrenheit' Double deriving Show

toFahrenheit' :: Celsius' -> Fahrenheit'
toFahrenheit' (Celsius' c) = Fahrenheit' ((c*9/5)+32)
main45 = do
    putStrLn "Enter temperature in Celsius: "
    celsiusInput <- getLine
    let celsiusValue' = Celsius' (read celsiusInput)
    let fahrenheitValue' = toFahrenheit' celsiusValue'
    putStrLn $ "Celsius: " ++ show celsiusValue'
    putStrLn $ "Fahrenheit: " ++ show fahrenheitValue'

--Q46: Basics Calculator --
main46 :: IO ()
main46 = do
    --readLn:
    -- you're reading a line from the console &
    -- parse it into a value (numeric type)
    putStrLn "Choose Operation (+,-,*,/): "
    operation <- getLine
    putStrLn "Enter first number: "
    num1 <- readLn
    putStrLn "Enter second number: "
    num2 <- readLn
    let result = case operation of
            "+" -> show (num1 + num2)
            "-" -> show (num1 - num2)
            "*" -> show (num1 * num2)
            "/" -> if num2 == 0 then "Division by zero!" else show (num1 / num2)
            _   -> "Invalid input."
    putStrLn $ "Result: " ++ result

--Q47: Shopping List Manager (add, remove, view) --
data Item = Item String deriving Show
type ShoppingList =[Item]

addItem :: ShoppingList -> String -> ShoppingList
addItem list itemName = Item itemName : list

removeItem :: ShoppingList -> String -> ShoppingList
removeItem [] _ = []
removeItem (Item item : rest) itemName
    | item == itemName = rest
    | otherwise = Item item : removeItem rest itemName

displayList :: ShoppingList -> IO()
displayList [] = putStrLn "Shopping List is empty."
displayList items = do
    putStrLn "Shopping List: "
    mapM_ (\(Item item) -> putStrLn item) items

manageShoppingList :: ShoppingList -> IO()
manageShoppingList currentList = do
    putStrLn ""
    putStrLn "Shopping List Manager!"
    putStrLn "1.Add Item\n2.Remove Item\n3.View Item\n4.Exit\nEnter Number you want: "
    choice <- getLine

    case choice of
        "1" -> do
            putStrLn "Enter item to add: "
            item <- getLine
            let newList = addItem currentList item
            manageShoppingList newList
        "2" -> do
            putStrLn "Enter item to remove: "
            item <- getLine
            let newList = removeItem currentList item
            manageShoppingList newList
        "3" -> do
            displayList currentList
            manageShoppingList currentList
        "4" -> do
            putStrLn "Exiting...."
        _ -> do
            putStrLn "Invalid input. Try Again."
            manageShoppingList currentList

main47 = do
    -- let currentList = ["apple", "cake", "banana"]
    manageShoppingList []

addToList :: [Item] -> IO [Item]
addToList items = do
    putStrLn "Enter an item to add:"
    newItem <- getLine
    let updatedList = Item newItem : items
    putStrLn "Item added to the list."
    putStrLn "Do you want to add another item? (yes/no)"
    choice <- getLine
    if choice == "yes" then addToList updatedList else return updatedList
main47A :: IO ()
main47A = do
    putStrLn "Welcome to the Shopping List Manager!"
    itemList <- addToList []
    putStrLn "Your Shopping List:"
    mapM_ print itemList

--Q48: Password Checker / To do list tracker--
isStrongPassword :: String -> Bool
isStrongPassword password = length password >=8 &&
                            any isLower password &&
                            any isUpper password &&
                            any isDigit password &&
                            not (all isAlphaNum password)

main48 = do
    putStrLn "Enter a password:"
    password <- getLine
    if isStrongPassword password
    then putStrLn "Password is strong!"
    else putStrLn "Password is weak."

specialChar :: String
specialChar = "@#$%^&*`()-_+={}|~\\/<>,.;:'?!"

passwordChecker :: IO()
passwordChecker = do
    putStrLn "Enter your password:"
    password <- getLine

    if length password < 8 || length password > 15
        then do
            putStrLn "This password length haven't reached 8 characters or more than 15 characters"
            passwordChecker
        else if any isSpace password 
            then do
                putStrLn "Cannot include space in password"
                passwordChecker
            else if any (`elem` specialChar) password
                then putStrLn "Setting password successfully" 
                else do
                    putStrLn "Must include special character" 
                    passwordChecker

main48A ::IO()
main48A = do passwordChecker

--Q49: Word count -- 
type WordCount = Int
count :: String -> WordCount
count text = length (words text)
--ghci> words "apple banana" -> ["apple","banana"]

countWords :: String -> WordCount
countWords text = foldr (\_ count -> count + 1) 0 (words text)

main49A = do
    putStrLn "Enter the text: "
    text <- getLine

    let wordCount = count text 
    putStrLn $ "There are " ++ show wordCount ++ " words."

--Q410: Data Transformation--
newtype Transform a = Transform { runTransform :: [a] -> [a] }
transformation transform = runTransform transform

main410 :: IO ()
main410 = do
    let doubleTransformation = Transform (\xs -> concatMap (\x -> [x, x]) xs)
    let incrementByOneTransformation = Transform (map (+1))

    let inputList = [1, 2, 3, 4, 5]

    let doubledList = transformation doubleTransformation inputList
    let incrementedList = transformation incrementByOneTransformation inputList

    putStrLn "Original List:"
    print inputList

    putStrLn "Doubled List:"
    print doubledList

    putStrLn "Incremented List:"
    print incrementedList

--Q411: Shopping Cart Calculator -- 
data Item' = Item' {name::String, price::Double} deriving Eq
type ShoppingCart = [Item']

itemsInStore :: [Item']
itemsInStore = [Item' "milk" 7.99, Item' "egg" 8.50, Item' "carrot" 1.50]

printItem :: Item' -> [Char]
printItem (Item' name price) = "Name " ++ show name ++ " Price: " ++ show price

calculateCost :: ShoppingCart -> Double
calculateCost = foldr (\item acc -> price item + acc )0

-- addCart :: ShoppingCart -> [Item'] -> Item' -> ShoppingCart
-- addCart cart store itemName = 
--     if itemName `elem` store then
--         itemName : cart
--     else cart

addCart :: ShoppingCart -> [Item'] -> String -> ShoppingCart
addCart cart store itemName =
    case find (\(Item' name _) -> name == itemName) store of
        Just (Item' _ price) -> Item' itemName price : cart
        Nothing -> cart

removeCart :: ShoppingCart -> String -> ShoppingCart
remoceCart [] _ = []
removeCart (item@(Item' cartItem _) : rest) itemName
    | cartItem == itemName = rest
    | otherwise = item : removeCart rest itemName

formatDouble :: Double -> String
formatDouble = printf "%.2f"

manageCart :: ShoppingCart -> IO()
manageCart currentCart = do
        putStrLn "\nWelcome to Mini Market!"
        putStrLn "🐓Items in the store:"
        mapM_ (putStrLn . printItem) itemsInStore    
        putStrLn $ "1.Add Item into cart\n2.Delete item from cart\n" ++
            "3.View cart\n4.CheckOut\n5.Exit\nEnter the number you want: "
        choice <- getLine

        case choice of
            "1" -> do
                putStrLn "Enter item name you want to add: "
                item <- getLine 
                let updatedCart = addCart currentCart itemsInStore item
                manageCart updatedCart
            "2" -> do
                putStrLn "Enter item name you want to remove: "
                item <- getLine
                let updatedCart = removeCart currentCart item
                manageCart updatedCart
            "3" -> do
                putStrLn "🛒Items in the cart: "
                mapM_ (putStrLn . printItem) currentCart
                manageCart currentCart
            "4" -> do
                putStrLn $ "Total cost is: " ++ formatDouble(calculateCost currentCart)
                manageCart currentCart
            "5" -> do
                putStrLn "Exiting..."
            _ -> do
                putStrLn "Invalid input. Try Again."
                manageCart currentCart

main411 = do
    manageCart []

--LAB 7 --
--Q75-
fibs :: [Integer]
fibs = 0 : 1 : [ n + m | (n,m) <- zip fibs (tail fibs) ]
-- Exercise Eleven
data Tree7 a = Leaf7 | Node7 (Tree7 a) a (Tree7 a) deriving Show
repeatTree :: a -> Tree7 a
repeatTree a = Node7 (repeatTree a) a (repeatTree a)
takeTree :: Int -> Tree7 a -> Tree7 a
takeTree 0 _ = Leaf7
takeTree _ Leaf7 = Leaf7
takeTree n (Node7 l a r) = Node7 (takeTree (n-1) l) a (takeTree (n-1) r)
replicateTree n = (takeTree n) . repeatTree

-- --Q76--
-- data RTree a = Leaf77 a | Node77 (RTree a) a (RTree a)

-- -- repeatTree function: produces an infinite tree of copies of the given element
-- repeatTree' :: a -> RTree a
-- repeatTree' x = Node77 (repeatTree' x) x (repeatTree' x)

-- -- takeTree function: produces a tree by taking a prefix of a given size from the input tree
-- takeTree' :: Int -> RTree a -> RTree a
-- takeTree' 0 _ = Leaf77 undefined -- Return a dummy Leaf for an empty tree
-- takeTree' n (Leaf77 x) = Leaf77 x
-- takeTree' n (Node77 l x r) = Node77 (takeTree' (n-1) l) x (takeTree' (n-1) r)

-- -- replicateTree function: produces a fixed-size tree of copies of a given element
-- replicateTree' :: Int -> a -> RTree a
-- replicateTree' n x = takeTree' n (repeatTree' x)

-- main77 = do
--     let repeatedTree = repeatTree' 3
--     print $ takeTree' 3 repeatedTree
--     let replicatedTree = replicateTree' 4 7
--     print replicatedTree
