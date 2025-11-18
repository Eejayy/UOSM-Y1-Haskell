import System.Random
import Data.Char (isLetter)
import Data.Char (isDigit, toLower)
import Data.List
import GHC.Base (IO(IO))

addNewLine :: (String, String) -> (String, String)
addNewLine (s, s') = (f s , f s')
    where f = \x -> (x++"\n")

add a b = a+b
add2 = \x y -> x+y
--add3 is curried version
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

