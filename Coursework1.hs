-- import Text.Read (Lexeme(String, Char))
-- import Data.Char (toUpper)
-- import GHC.Exts.Heap (GenClosure(key))
-- import Data.Char (ord,chr)
-- import Data.Binary (decode)

-- removeNonLetter st = [c | c <- st, c `elem` ['A'..'z']]

-- main :: IO()
-- main = do 
--     -- wordStr :: String
--     let wordStr = "Hello"

--     let wordUpper = map toUpper (removeNonLetter wordStr)
--     let keyUpper = map toUpper (removeNonLetter "Key@123")
--     let (cipherEn, cipherDe) = vigenere keyUpper
--     let encrypted = cipherEn wordUpper 
--     let decrypted = cipherDe encrypted
--     -- let encrypted = cipherEn wordUpper keyUpper
--     -- let decrypted = cipherDe encrypted keyUpper
--     putStrLn $ "The original sentences : " ++ wordUpper
--     putStrLn $ "The encrypt : " ++ show encrypted
--     putStrLn $ "The decrypt : " ++ show decrypted

-- vigenere :: String -> (String -> String, String->String)
-- vigenere keyUpper = (cipherEn, cipherDe)
--     where
--         cipherEn w =zipWith encode w (cycle keyUpper)
--         cipherDe w = zipWith decode w (cycle keyUpper)

--         encode a b = chr $ 65 + mod (ord a+ ord b) 26
--         decode a b = chr $ 65 +mod (ord a - ord b) 26


-- -- cipherEn :: [Char] -> [Char] -> [Char]
-- -- cipherEn [] key = []
-- -- cipherEn w [] = []
-- -- cipherEn (s:ws)(k:ks)= (encode s k):(cipherEn ws (ks ++ [k]))
-- --     where
-- --         encode a b = chr $ 65 + mod (ord a+ ord b) 26

-- -- cipherDe :: [Char] -> [Char] -> [Char]
-- -- cipherDe [] k = []
-- -- cipherDe w [] = []
-- -- cipherDe (w:ws) (k:ks) = (decode w k):(cipherDe ws (ks ++ [k]))
-- --     where 
-- --         decode a b = chr $ 65 +mod (ord a - ord b) 26

import Text.Read (Lexeme(String, Char))
import Data.Char ( toUpper, ord, chr )
-- import GHC.Exts.Heap (GenClosure(key))
import Data.Binary (decode)

--only make the string left letters only (symbol,  numbers are removed)
removeNonLetter st = [c | c <- st, c `elem` ['A'..'z']]

main :: IO()
main = do
    let wordStr = "Hello"
    --change the String and Key into upper case
    let wordUpper = map toUpper (removeNonLetter wordStr)
    let keyUpper = map toUpper (removeNonLetter "Key@123")
    let (cipherEn, cipherDe) = vigenere keyUpper
    let encrypted = cipherEn wordUpper
    let decrypted = cipherDe encrypted

    putStrLn $ "The original sentences : " ++ wordUpper
    putStrLn $ "The encrypt : " ++ show encrypted
    putStrLn $ "The decrypt : " ++ show decrypted
--encrypt and decrypt the String/ Encrypted String to decrypted string
vigenere :: String -> (String -> String, String->String)
vigenere keyUpper = (cipherEn, cipherDe)
    where
        cipherEn w =zipWith encode w (cycle keyUpper)
        cipherDe w = zipWith decode w (cycle keyUpper)

        encode a b = chr $ 65 + mod (ord a+ ord b) 26
        decode a b = chr $ 65 +mod (ord a - ord b) 26