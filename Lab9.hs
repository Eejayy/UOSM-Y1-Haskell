import Control.Monad (when)
--Q91:-
putStr' :: String -> IO()
putStr' str = sequence_ [putChar c | c <- str]

main91 = do
    putStr' "HellO, World!\n"

--Q91--
type Board = [Int]
putBoard :: Board -> IO()
putBoard board = putBoardAux board 1

putBoardAux :: Board -> Int -> IO()
putBoardAux [] _ = return ()
putBoardAux (stones :rest) rowNum = do
    putStrLn $ "Row " ++ show rowNum ++ ": " ++ replicate stones '*'
    putBoardAux rest (rowNum +1)

main92 = do
    let nimBoard = [3,5,2,7,1] --replaice with your nim board configuration
    putBoard nimBoard

--Q93: --
putBoard2 :: Board -> IO()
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