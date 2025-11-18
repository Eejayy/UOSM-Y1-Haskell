-- import Distribution.Simple.Utils (xargs)
import System.Random
import Data.List
import GHC.Base (IO(IO))
import Data.Char
import Text.Printf (printf)
import Control.Monad (when)


removeNonUppercase :: String -> String
removeNonUppercase st = [c |c <- st, c `elem` ['A'..'Z']]
a= ['a','b','c','D']
b="KokShaoAi"

addThree :: Int -> Int -> Int -> Int
addThree x y z = x+y+z 

factorial  :: Integer -> Integer
factorial n = product [1..n]

circumference :: Float -> Float
circumference r = 2 * pi * r 

--function :: T -> [String]
--function T = Bool

{-}
evenNo n = if n `mod` 2 ==0 then True else "Is odd"

splitFrom :: Int -> [a] -> ([a],[a]) 
splitFrom n xs = (take n xs, drop n xs)
-}


--halve :: [a] -> ([a],[a])
--n = length xs `div` 2
--halve xs = (take n xs, drop n xs )
           --where n = length xs `div` 2

quadroots :: Float -> Float -> Float -> String
quadroots a b c
    | a == 0 = error "Not quadratic"
    | b*b-4*a*c == 0 = "Root is " ++ show centre
    |otherwise = "Upper root is " ++ show (centre + offset) ++ " Lower root is " ++ show (centre - offset)

    where discriminant = b * b -4*a*c
          centre = -b/2*a
          offset = sqrt(discriminant)/2*a

addWithTen :: Int -> Int
addWithTen x =
    let a=5 in
    let b=5 in
    a+b+x

addWithTen' :: Int -> Int
addWithTen' x = a+b+x
    where a=5
          b=5

hasEvenLength :: [a] -> Bool
hasEvenLength xs = 
    let l = length xs in
    if l == 0 then error "Empty List"
    else if l `mod` 2 == 0 then True
    else False

hasEvenLength' :: [a] -> Bool
hasEvenLength' xs
    | l == 0 = error "Empty List"
    | l `mod` 2 == 0 = True
    | otherwise = False
    where l = length xs

hasEvenLength'' :: [a] -> Bool
hasEvenLength'' [] = error "Empty List"
hasEvenLength'' (x:xs) = (length (x:xs)) `mod` 2 == 0


--3️⃣LAB33️⃣------------------------------------------------------------------------------------------------------------------------------
addNewLine :: (String, String) -> (String, String)
addNewLine (s, s') = (f s , f s')
    where f = \x -> (x++"\n")

add a b = a+b
add2 = \x y -> x+y
--add3 is curried version
add3 :: Integer -> Integer -> Integer
add3 = \x -> \y -> x+y

--Q1: Guard - temperature--
main1 :: IO()
main1 = do   
    putStrLn "Enter the temperature: "
    temperatureStr <-getLine
    --get input from the user on shell
    let temperature = read temperatureStr :: Int
    --convert String to int
    printWeather temperature

--Declare function
--(-> IO()) defiense that it will print out as return value
printWeather :: Int -> IO()
--use guard to check the temperature
printWeather temp
    | temp > 40 = putStrLn "Weather is hot"
    | temp < 20 = putStrLn "Weather is not hot"
    | otherwise = putStrLn "Weather is fine"

--Q2 If-else - electric unit --
main2 :: IO()
main2 = do
    putStrLn "Enter the consumed eletric units:"
    unitsStr <- getLine          --read input
    let consumedUnits = read unitsStr :: Double
    let surchargeLimit =300
    let surchargeRate =0.10 --10% surchage rate

    let surchargeAmount = if consumedUnits > surchargeLimit 
        then (consumedUnits - surchargeLimit) * surchargeRate 
        else 0.0
    let totalBill = consumedUnits + surchargeAmount

    if surchargeAmount >0.0 
        then putStrLn $ "You need to pay a surcharge of $ " ++ show surchargeAmount 
        else putStrLn "No surcharge is required."

    putStrLn $ "Total bill amount: $ " ++ show totalBill

--Q3 Pattern Matching or Guards - salary--
main3 :: IO()
main3 = do
    putStrLn "Enter your salary (in Rs.): "
    salaryStr <- getLine
    let salary = read salaryStr ::Double
    putStrLn "Do you own a car? (yes/no)"
    carOwnership <- getLine
    let category = assessCategory salary carOwnership
    putStrLn $ "Your category is: " ++ category

assessCategory :: Double -> String -> String
assessCategory salary "yes" | salary >10000 = "Executive Grade"
assessCategory _ "yes" = "Officer"
assessCategory _ "no" = "Officer"
assessCategory _ _ = "Invalid Input"


--Q4  Pattern Matching or Guards - grade--
main4 :: IO()
main4 = do
    putStrLn "Enter your grade: "
    gradeStr <- getLine

    let category = giftCategory gradeStr
    putStrLn $ "Your grade is " ++ show gradeStr ++ " and you will " ++ category 
    
giftCategory :: String -> String
giftCategory "A" = "Get 4 books"
giftCategory "B" = "Get 2 books"
giftCategory "C" = "Get 1 pencil box"
giftCategory "D" = "Nothing"


--Q5 vowel / consonant checking--
main5 :: IO()
main5 = do
    putStrLn "Enter a character:"
    chtStr <- getLine

    let isVowel = chtStr `elem` ["a","e","i","o","u"]

    let character = characterCategory isVowel
    putStrLn $ "The sentences is vowel or not: " ++ show character

characterCategory :: Bool -> String
characterCategory True = "is vowel"
characterCategory False = "is consonant"

--Q6 Random (1-49) lotto number-- 
main6 :: IO()
main6 = do
    --Function to generate a random list of 6 unique numbers from 0 to 49
    --gets the standard random number generator (getStdGen) and binds it to the variable g.
    g <- getStdGen
    --generator g and an empty list [] --> binds to a tuple
    let(list, newGen) = randomlist g []
    putStrLn "Random numbers: "
    print list

    -- sequence action binds to a variable
    lists <- sequence $ replicate 10 $ randomlist' 0 50
    mapM_ printList lists

--"For the following function or type to work, the type g must be an instance of the RandomGen type class."
randomlist :: RandomGen g => g -> [Int] -> ([Int],g)
randomlist gen numbers
    --numbers: list name, detect is it full or not
    | length numbers == 6 = (numbers, gen)
    | otherwise = randomlist newGen (randomNumber : numbers)
    --adding randomNumber to the front of the existing list numbers.
    where
        --(get a randomNumber between 1-49, with an updated generator)
        (randomNumber, newGen) = randomR (1,49) gen

randomlist' :: Int -> Int -> IO [Int]
randomlist' a b = do
    g1 <- newStdGen
    --randomRs: produces an infinite list of random numbers between a and b
    --nub: removes duplicate elements from a list.
    --take 6:  takes the first 6 elements from the list
    return $ take 6 $ nub $ randomRs (a,b) g1

printList :: [Int] -> IO()
-- printList lists = concatMap (\x -> show x ++ " ")
printList list = do
    --unwords: takes a list of strings & concatenates them into a single string
    --separating each string with a space character
    putStrLn (unwords $ map show list)
    putStrLn ""

main61 :: IO()
main61 = do
    -- Getting the global random number generator
    --generate same number at the few seconds
    gen1 <- getStdGen

    -- Generating a random number using the global generator
    let (randomNumber1, _) = randomR (1, 100 :: Int) gen1

    gen2 <- getStdGen
    let (randomNumber2, _) = randomR (1, 100 ::Int) gen2
    -- Note: The global generator 'gen' is automatically updated, so subsequent calls to 'getStdGen' will reflect the new state.

    putStrLn $ "Random number 1: " ++ show randomNumber1
    putStrLn $ "Random number 2: " ++ show randomNumber2


    --Function to generate a random list of 6 unique numbers from 0 to 49
    --gets the standard random number generator (getStdGen) and binds it to the variable g.
    gen3 <- newStdGen
    -- Generating a random number using the new generator
    --generate different number each time
    let (randomNumber3, _) = randomR (1, 100 :: Int) gen3

    gen4 <- newStdGen
    let (randomNumber4, _) = randomR (1, 100 ::Int) gen4

    putStrLn $ "Random number 1: " ++ show randomNumber3
    putStrLn $ "Random number 2: " ++ show randomNumber4

--Q7 Combination-  email passwords--
combinationOf :: Int -> [a] -> [[a]]
combinationOf 0 _ = [[]]
--combinationOf 1 range is mapping the rest number with the previous one
combinationOf 1 range = map (:[]) range -- Base case
combinationOf length range = [i:s | i <- range, s <- combinationOf (length-1) range] -- Recursive case

--Q8 array column-- 
createRectArr :: Int -> [[Int]]
createRectArr cols  = [[cols+1 | cols <- [0..cols-1]]]

main8 :: IO()
main8 = do
    let cols = 10
    let arr = createRectArr cols
    mapM_ print arr
    --mapM_ :  returns a computation with a result type of () (unit),  it discards the results.
    --mapM : collects the results in a list, 
    --and then sequences these results -> returns computation that encapsulates the list of results.

--Q9 Split/ Telephone number--
numberToList :: Integer -> [Int]
numberToList n = map (\c -> read [c]::Int) (show n)
--c is each character in the string
--read [c] ::Int means converts character 'c' -> an integer
--read: is used to parse a string
--map: apply lambda function to each element of the string '1234567890'
--result: [1,2,3,4,5,6,7,8,9,0]

splitFst3 :: String -> String
splitFst3 xs = take 3 xs

splitMdl46 :: String -> String
splitMdl46 xs = drop 3 (take 6 xs)
--splitAt4to6 xs = take 3 arr where arr = drop 3 xs

splitLst3 :: String -> String
splitLst3 xs = drop 6 xs

main9 :: IO()
main9 = do
    putStrLn "Enter you 10 digit number: "
    numberStr <- getLine
    let number = numberStr
    let area = splitFst3 number
    let exchange = splitMdl46 number
    let lastNum = splitLst3 number
    putStrLn $ "Original Number: " ++ number
    putStrLn $ "Area: " ++ area
    putStrLn $ "Exchange: " ++ exchange
    putStrLn $ "Number: " ++ lastNum
    putStrLn $ "Formatted: (" ++ area ++ ")" ++ exchange ++ "-" ++ lastNum

--Q10 Calculator--
main10 :: IO()
main10 = do
    putStrLn "\nCalculator \nSelect an operation: "
    putStrLn "1.Add \n2.Subtract \n3.Multiply \n4.Divide \n5.Quit"
    putStr "Enter your choice: "
    choice <- getLine

    putStr "Enter 1st number: "
    n1 <- getLine
    let num1 = read n1 :: Double
    putStr "Enter 2nd number: "
    n2 <- getLine
    let num2 = read n2 :: Double

    case choice of
        "1" -> do
            let result = num1 + num2
            putStrLn $ "Result: " ++ show result
            main10
        "2" -> do
            let result = num1 - num2
            putStrLn $ "Result: "++ show result
            main10
        "3" -> do
            let result = num1 * num2
            putStrLn $ "Result: "++ show result
            main10
        "4" -> do
            let result = num1/num2
            putStrLn $ "Result: "++ show result
            main10
        "5" -> putStrLn "Quit"
        _ -> do
            putStrLn "Invalid choice"
            main10

--Q11 list comprehension - square and grid--
grid :: Int -> Int -> [(Int, Int)]
grid m n = [(x,y) | x <- [0..m], y <- [0..n]]

square :: Int -> [(Int, Int)]
square n = [(x,y) | x <- [0..n], y <- [0..n], x/=y]

--Q12 Pythagoras Theorem--
pyths :: Int -> [(Int, Int, Int)]
pyths n = [(x,y,z) | x <- [1..n], y <- [1..n], z <- [1..n], x^2 + y^2 == z^2]

--Q13 Palindrome--
main13 :: IO()
main13 = do
    putStrLn "Enter a string: "
    input <- getLine
    let result = isPalindrome input
    if result
        then putStrLn $ input ++ " is a palindrome! The reverse result is same: " ++ reverse (removeNonLetter input)
        else  putStrLn $ input ++ " is a not palindrome! The reverse result is not same: " ++ reverse (removeNonLetter input)

isPalindrome :: String -> Bool
isPalindrome s = cleanedStr== reverse cleanedStr
    where cleanedStr = removeNonLetter s

removeNonLetter :: String -> String
removeNonLetter input = map toLower (filter (\c -> isLetter c || isDigit c || c == ' ' ) input)

main13A :: IO()
main13A = do
    putStrLn "Enter a string: "
    wordStr <- getLine
    let result = isPalindrome wordStr
    if result
        then putStrLn $ wordStr ++ " is a panlindrome!"
        else putStrLn $ wordStr ++ " is not a panlindrome!"

isPalindromeA :: String -> Bool
isPalindromeA s = isPalindromeA' (normalizeString s)
  where
    isPalindromeA' [] = True --base case 1: length =0 (even number string)
    isPalindromeA' [_] = True -- base case 2: length =1 (odd number string)
    isPalindromeA' (x:xs) | x == lastChar = isPalindromeA' middle
                         | otherwise = False
                         --compare the fst character with the last character right now "123321" x=1 w/ lst=1 
                         -- if same, recursive called (true call "12332"), (the x will increment one- to next index)
                         -- compare the left string which is "12332"
                         --compare again: x="2" w/ lst= "2" 
      where
        lastChar = last xs
        middle = init xs --eliminate the last char

normalizeString :: String -> String
normalizeString = filter (`elem` ['a'..'z'] ++ ['A'..'Z']++ ['0'..'9'])

--Q14 Merge Sort-->
mergeSort :: (Ord a) => [a] -> [a]
mergeSort [] = [] --Base case: an empty list is already sorted
mergeSort [x] = [x] --Base case: a list with 1 element is already sorted
mergeSort xs = merge (mergeSort fstHalf) (mergeSort sndHalf)
    where (fstHalf, sndHalf) = splitAt (length xs `div` 2) xs

merge :: (Ord a) => [a] -> [a] -> [a]
merge [] ys = ys --if one of the list is empty, return the other list
merge xs [] = xs
merge (x:xs) (y:ys)
    | x <= y  = x : merge xs (y:ys) --compare the first elements and merge
    | otherwise = y : merge (x:xs) ys

main14 :: IO()
main14 = do
    putStrLn "Enter a unsorted list: "
    listStr <- getLine
    let unsortedList = map read (words listStr) :: [Int]
    --words function: split a string into a list of words
    let sortedList = mergeSort unsortedList
    putStrLn $ "Unsorted List: " ++ show unsortedList
    putStrLn $ "Sorted List: " ++ show sortedList

--Q15 Tree Traversal--
data BinaryTree a = Leaf a | Node a (BinaryTree a) (BinaryTree a) | EmptyTree deriving (Show)

inOrderTraversal :: BinaryTree a -> [a]
inOrderTraversal EmptyTree = []
-- inOrderTraversal (Leaf x) = [x]
inOrderTraversal (Node x left right) = inOrderTraversal left ++ [x] ++ inOrderTraversal right

preOrderTraversal :: BinaryTree a -> [a]
preOrderTraversal EmptyTree = []
-- preOrderTraversal (Leaf x) = [x]
preOrderTraversal (Node x left right) = [x] ++ preOrderTraversal left ++ preOrderTraversal right

postOrderTraversal :: BinaryTree a -> [a]
postOrderTraversal EmptyTree = []
-- postOrderTraversal (Leaf x) = [x]
postOrderTraversal (Node x left right) = postOrderTraversal left ++ postOrderTraversal right ++ [x]

main15 :: IO()
main15 = do
    let tree =
                Node
                    1
                    (Node
                        2
                        (Node 3 EmptyTree EmptyTree)
                        (Node 4 EmptyTree EmptyTree))
                    (Node
                        5
                        (Node
                            6
                            (Node 7 EmptyTree EmptyTree)
                            EmptyTree)
                        (Node 8 EmptyTree EmptyTree))

    putStrLn "In-order traversal:"
    print (inOrderTraversal tree)

    putStrLn "Pre-order traversal:"
    print (preOrderTraversal tree)

    putStrLn "Post-order traversal:"
    print (postOrderTraversal tree)

--Q16 Guessing Characters -- 
main16 :: IO()
main16 = do
    g16 <- newStdGen
    let randomChar = fst $ randomR ('A', 'Z') g16
    putStrLn $ "\nRandom Char: " ++ [randomChar]

    let chances = 5
    result <- guessChar randomChar chances
    print result

guessChar :: Char -> Int -> IO ()
guessChar randomChar chances
    | chances == 0  = do
        putStrLn $ "Sorry, you've run out of chances. The correct character was: " ++ [randomChar] ++ "\nGood Bye!"
    |otherwise = do
        putStr "Enter a character within A to Z (Capital):"
        guess <- getChar
        let userGuess = guess
        if userGuess `elem` ['A'..'Z']
            then do
                if userGuess == randomChar
                    then do
                        putStrLn "\nCongratulations! You guessed the correct character."
                    else do
                        if userGuess < randomChar
                            then putStrLn "\nYour choice is less than the guess character."
                            else putStrLn "\nYour choice is greater than the guess character."
                        guessChar randomChar (chances-1)
            else do
                putStrLn "Invalid input. You must choose from capital A to capital Z."
                guessChar randomChar chances


-- Q17 Hangman Game (Guess the word)--
main17 :: IO()
main17 = do
    let chances = 20
    let wordLists = ["apple", "banana", "ballon", "cat", "doggy"]
    randomWord <- getRandomWord wordLists
    putStrLn $ "Random word: " ++ randomWord

    guessWordLoop [] randomWord chances

    -- -- Another way to random get the word: --
    -- g17 <- newStdGen
    -- let (index17, _) = randomR (0, length wordLists - 1) g17
    -- putStrLn $ "Random index: " ++ show index17 ++ "\nThe word is: " ++ show (wordLists!!index17)

getRandomWord :: [a] -> IO a
getRandomWord xs = do
    index17 <- randomRIO (0, length xs-1)
    return (xs !! index17)
    -- ['A','B','C'] !! 2 mean take element which is in index 2 = 'C'

updateGuessWord :: [Char] -> String -> String
updateGuessWord userList guessWord = [if c `elem` userList then c else '_' | c <- guessWord]

guessWordLoop :: [Char] -> String -> Int -> IO()
guessWordLoop guessList guessWord chances
    | chances == 0 = putStrLn $ "Sorry, you are out of guessing chances. The guess word is: " ++ guessWord
    | all (`elem` guessList) guessWord = putStrLn $ "Congratulations! The word is: " ++ show guessWord 
    | otherwise = do
        putStrLn ""
        putStrLn $ "The word: " ++ updateGuessWord guessList guessWord
        putStrLn $ "The chances left: " ++ show chances
        putStr "Enter a character: "
        input <- getChar
        let userChar = input
        if userChar `elem` ['a'..'z']
            then do
                let newGuessList = userChar : guessList
                if userChar `elem` guessWord 
                    then do
                        putStrLn "\nCorrect!"
                        guessWordLoop newGuessList guessWord (chances-1)
                    else do
                        putStrLn "\nIncorrect word."
                        guessWordLoop newGuessList guessWord (chances-1)
            else do
                putStrLn "\nInvalid Input. Try again."
                guessWordLoop guessList guessWord chances

main17A :: IO()
main17A = do 
    putStrLn "Try to guess the word by entering one letter everytime!"
    word <- getRandomWord17A
    let maxGuesses = length word +2 ---Adjust the number of allowed chances
    gameLoop word [] maxGuesses

--Function to generate a random word from the predefined wordlist  
getRandomWord17A :: IO String
getRandomWord17A = do
--     wordList :: [String]
    let wordList = ["programming", "java", "google", "haskell", "home", "visual", "waterbottle"]
    index <- randomRIO(0, length wordList -1)
    return (wordList !! index) -- !! is the position from the list

--Function to display the word with guessed letters
displayWord :: String -> [Char] -> String
displayWord word guessedChars = [if c `elem` guessedChars then c else '_' | c <- word ]

--Function to check if a character is in the range of a to z
isValidChar :: Char -> Bool
isValidChar c = c >= 'a' && c <= 'z'

--Function to play the game
gameLoop :: String ->  [Char] -> Int -> IO()
gameLoop word guessedChars remainingChances = do
    putStrLn $ "Word:" ++ displayWord word guessedChars
    putStrLn $ "Remaining Chances: " ++ show remainingChances

    if remainingChances == 0 
        then putStrLn $ "Chances finished already! The word is " ++ word
        else if all (`elem` guessedChars) word --guessedChars 
            then putStrLn "Congratulations!"
            else do 
                putStr "Guess a letter: "
                guess <- getChar 
                enterUse <- getLine
                if isValidChar guess && guess `notElem` guessedChars
                      then do 
                          let newGuessed  = guess : guessedChars
                          if  guess `elem` word
                            then gameLoop word newGuessed remainingChances 
                            else gameLoop word newGuessed (remainingChances-1)
                      else do
                          putStrLn "Invalid Guess!"
                          gameLoop word guessedChars remainingChances

--Q18 Tic Tac Toe -- 
type Board = [String]

main18 :: IO()
main18 = do
    putStrLn "'----- Tic Tac Toe -----"
    playGame createBoard 'X'

--Initialise empty 3x3 board
createBoard :: Board
createBoard = ["123", "457", "789"]

-- turn createBoard -> 123 \n 456 \n 789
displayBoard :: Board -> IO()
displayBoard board = mapM_ putStrLn board

--check if the game is over (win or draw)
isGameOver :: Board -> Bool
isGameOver board = any checkWin(rows ++ columns ++ diagonals) || isFull
    where
        rows = board
        columns = transpose board
        diagonals = [[board !! 0 !! 0, board !! 1 !! 1, board !! 2 !! 2], [board !! 0 !! 2, board !! 1 !! 1, board !! 2 !! 0]]
        checkWin [a, b, c] = a `notElem` ['1'..'9'] && a==b && b==c
        isFull = all (`notElem` ['1'..'9']) (concat board)

--update the move in the board (replace with X or O)
updateBoard :: Char -> Char -> [String] -> [String]
updateBoard _ _ [] = [] --base case
updateBoard oldChar newChar (x:xs) =
    map (\c -> if c == oldChar then newChar else c) x : updateBoard oldChar newChar xs

playGame :: Board -> Char -> IO()
playGame board player = do
    displayBoard board
    putStr $ "Player " ++ [player] ++ ", enter your the number you want to move to: "
    move <- getChar
    enterUse <- getLine
    if move `elem` ['1'..'9'] --move >= '1' && move <= '9' 
        then do
            let newBoard = updateBoard move player board
            if isGameOver newBoard
                then do
                    putStrLn "Game Over!"
                    displayBoard newBoard
                else playGame newBoard (if player == 'X' then 'O' else 'X')
        
        else do
            putStrLn "Invalid Input. Try again."
            playGame board player

--4️⃣LAB44️⃣--------------------------------------------------------------------------------------------------------------------------------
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
addE41 :: Int -> Int -> Int
addE41 x y = x + y

--Using foldl to find the sum of a list of number
sumOfList :: [Int] -> Int
sumOfList numbers = foldl addE41 0 numbers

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
data Contact = PersonT3 Email | Business PhoneNumber

--Usage:
aliceContact :: Contact
aliceContact = PersonT3 "alice@example.com"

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
data Tree a = LeafT3 a | Branch (Tree a) (Tree a)

intTree :: Tree Int
intTree = Branch (LeafT3 1) (Branch (LeafT3 2) (LeafT3 3))

stringTree :: Tree String
stringTree = LeafT3 "Haskell"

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
data Tree1 a = Leaf1 a | NodeT2 (Tree1 a) a (Tree1 a) deriving Show

sampleTree :: Tree1 Int
sampleTree = NodeT2 (Leaf1 1) 2 (NodeT2 (Leaf1 3) 4 (Leaf1 5))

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

--6️⃣LAB 5 & 66️⃣ (OWN HS)----------------------------------------------------------------

--LAB 7 ----------------------------------------------------------------------------------------------------------------------------------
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


--9️⃣LAB99️⃣--------------------------------------------------------------------------------------------------------------------------------
--Q91:-
putStr' :: String -> IO()
putStr' str = sequence_ [putChar c | c <- str]

main91 = do
    putStr' "HellO, World!\n"

--Q91--
type Board91 = [Int]
putBoard :: Board91 -> IO()
putBoard board = putBoardAux board 1

putBoardAux :: Board91 -> Int -> IO()
putBoardAux [] _ = return ()
putBoardAux (stones :rest) rowNum = do
    putStrLn $ "Row " ++ show rowNum ++ ": " ++ replicate stones '*'
    putBoardAux rest (rowNum +1)

main92 = do
    let nimBoard = [3,5,2,7,1] --replaice with your nim board configuration
    putBoard nimBoard

--Q93: --
type Board93 = [Int]
putBoard2 :: Board93 -> IO()
putBoard2 board = sequence_ [putChar line | n <-board, line <- replicate n '*' ++ "\n"]

main93 = do
    let nimBoard = [1,3,5,2,1]
    putBoard2 nimBoard

--Q94: --
adder ::IO ()
adder = do 
    putStrLn "How many numbers? "
    number <- getLine
    let numOfInt = read number :: Int 
    let list = [1..numOfInt]
    total <- addNumbers numOfInt []
    putStrLn $ "Total is " ++ show (foldr (+) 0 total)

addNumbers :: Int -> [Int] -> IO [Int]
addNumbers 0 list = return list
addNumbers n list = do
    input <- getLine
    let number = read input :: Int 
    addNumbers (n-1) (number : list)

main94 = do
    adder

--Q95:--
adder2 :: IO()
adder2 = do
    putStrLn "How many numbers?"
    n <- readLn
    numbers <- sequence (replicate n readNumber2)
    let total = sum numbers 

    putStrLn $ "The total is " ++ show total

readNumber2 :: IO Int
readNumber2 = do
    putStrLn "Enter a number: "
    readLn

--Q96:--
readLine1 :: String -> IO String
readLine1 currentLine = do
    char <- getCh
    case char of
        '\n' -> do
            putStrLn ""  
            return currentLine
        '\DEL' -> do
            when (not $ null currentLine) $ do
                putStr "\b \b" 
            readLine1 (init currentLine)
        _ -> do
            putChar char
            readLine1 (currentLine ++ [char])
getCh :: IO Char
getCh = do
    c <- getChar
    return c
main96 :: IO ()
main96 = do
    putStrLn "Enter a line:"
    input <- readLine1 ""
    putStrLn $ "You entered: " ++ input