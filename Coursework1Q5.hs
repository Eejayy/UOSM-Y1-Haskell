-- import Data.Char (ord, intToDigit, chr)
-- import Distribution.Parsec (CabalParsing)

-- hexToDec :: String -> [Int]
-- hexToDec hexStr = map (hextonum) hexStr
-- -- hexToDec hexStr = [hextonum c i | (c,i) <- zip hexStr [1..]]

-- decToHex :: Int -> [Char]
-- decToHex decStr = [numtohex decStr]

-- -- hex x = if x `elem` [0..9] == x
-- --         else if x `elem` ['a'..'f'] == 10 + ord 'a' - ord x
-- --         else x 'elem' ['A' .. 'F'] == 10 + ord 'a' - ord x

-- hextonum :: Char -> Int
-- hextonum x
--     | x `elem` ['0'..'9'] = (ord x - ord '0')
--     | x `elem` ['a'..'f'] = (10 + ord x - ord 'a')
--     | x `elem` ['A' .. 'F'] = (10 + ord x - ord 'A')
--     | otherwise = error  ("Invalid input.")

-- numtohex :: Int -> Char
-- numtohex x
--     | x `elem` [0..9] = intToDigit x
--     | x `elem` [10..15] = chr (x + 55)
--     | otherwise = error  ("Invalid input.")

-- main :: IO()
-- main = do
--     putStrLn "Enter a heximal: "
--     input <- getLine
--     let result = hexToDec input
--     putStrLn $ "Hexadecimal:  " ++ show input
--     putStrLn $ "Decimal: " ++ show result

--     putStrLn "Enter a decimal: "
--     input2 <- getLine
--     let result2 = decToHex (read input2)
--     putStrLn $ "Decimal: " ++ show input2
--     putStrLn $ "Hexadecimal:  " ++ show result2

import Data.Char (ord, intToDigit, chr)
import Distribution.Parsec (CabalParsing)

--receive String input and return a list of Int
hexToDec :: String -> [Int]
hexToDec = map hextonum

--receive Int input and return a list of char
decToHex :: Int -> [Char]
decToHex decStr = [numtohex decStr]

--change hexadecimal to decimal and do guards
hextonum :: Char -> Int
hextonum x
    | x `elem` ['0'..'9'] = ord x - ord '0'
    | x `elem` ['a'..'f'] = 10 + ord x - ord 'a'
    | x `elem` ['A' .. 'F'] = 10 + ord x - ord 'A'
    | otherwise = error  "Invalid input."

--change decimal to hexadecimal and do guards
numtohex :: Int -> Char
numtohex x
    | x `elem` [0..9] = intToDigit x
    | x `elem` [10..15] = chr (x + 55)
    | otherwise = error  "Invalid input."

main :: IO()
main = do
    putStrLn "Enter a hexadecimal: "
    input <- getLine
    let result = hexToDec input
    putStrLn $ "Hexadecimal:  " ++ show input
    putStrLn $ "Decimal: " ++ show result

    putStrLn "Enter a decimal: "
    input2 <- getLine
--the input will become Int type
    let result2 = decToHex (read input2)
    putStrLn $ "Decimal: " ++ show input2
    putStrLn $ "Hexadecimal:  " ++ show result2