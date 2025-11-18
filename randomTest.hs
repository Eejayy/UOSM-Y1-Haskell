import System.Random 
import Data.List

main:: IO()
main = do
    lists <- sequence $ replicate 10 $ randomlist 0 50
    -- let result = printList lists 
    -- putStrLn result
    mapM_ printList lists
    
randomlist :: Int -> Int -> IO [Int]
randomlist a b = do
    g <- newStdGen 
    return $ take 6 $ nub $ randomRs (a,b) g 

printList :: [Int] -> IO()
-- printList lists = concatMap (\x -> show x ++ " ")
printList list = do
    putStrLn (unwords $ map show list)
    putStrLn ""
    -- putStr "["
    -- putStrLn (intercalate ", " (map show list))
    -- putStr "]\n"
    -- mapM_ (\line -> putStr $ show line ++ if line /= last list then ", " else "]") list


    
    -- gen <- newStdGen 
    -- let rs = take 6 . nub $ randomRs (0, 50) gen :: [Int]
    -- print rs