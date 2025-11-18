
-- import Data.List
-- import Data.Ord

-- length' :: (Num b) => [a] -> b
-- length' [] = 0
-- length' (_:xs) = 1 + length' xs

-- countFrequency :: String -> [(Char, Int)]
-- countFrequency text = sortBy (comparing $ Down . snd) $ map (\c -> (head c, length c)) (group (sort text))

-- groupCharacters :: Int -> String -> [String]
-- groupCharacters n ct = [ [c | (i, c) <- zip [1..] ct, (i - 1) `mod` n == j] | j <- [0..n-1] ]

-- frequency :: Int -> String -> [[(Char, Int)]]
-- frequency n ct =
--     let groupedText = groupCharacters n ct
--     in map countFrequency groupedText

-- main :: IO ()
-- main = do
--     let ct = "HEHLO"
--     let key = "HI"
--     let n = length' key
--     let output = frequency n ct
--     putStrLn $ "Frequency analysis results: \n" ++ show output

import Data.List
import Data.Ord
import Control.Monad

-- Calculate the length of a list
length' :: (Num b) => [a] -> b
length' = foldr (const (+ 1)) 0

-- Count the frequency of characters in a string
calculateFrequency :: String -> [(Char, Int)]
calculateFrequency text = sortBy (comparing $ Down . snd) $ do
    c <- nub (sort text)
    return (c, length (filter (== c) text))

-- Group characters in the string into n parts
splitCharacters :: Int -> String -> [String]
splitCharacters n ct = map (\(i, c) -> [c | (j, c) <- zip [1..] ct, (j - 1) `mod` n == i]) $ zip [0..n-1] ct

-- Analyze character frequency in groups
frequency :: Int -> String -> [[(Char, Int)]]
frequency n ct = map calculateFrequency (splitCharacters n ct)

main :: IO ()
main = do
    let ct = "HEHLO"
    let key = "HI"
    let n = length' key
    let output = frequency n ct
    putStrLn $ "Frequency analysis results: \n" ++ show output
