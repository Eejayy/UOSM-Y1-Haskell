import Text.XHtml (rev)
import Distribution.Simple.Utils (xargs)
import Data.Time.Format.ISO8601 (yearFormat)
lucky :: Int -> String
lucky 7 = "LUCKY NUMBER SEVEN!"
lucky x = "Sorry, you're out of luck, pal!"

notTest :: Bool -> Bool
notTest False = True
notTest True = False

nonZero :: Int -> Bool
nonZero 0 = False
nonZero _ = True

(&&) :: Bool -> Bool -> Bool
True && b = b
False && _ = False

sayMe :: Int -> String
sayMe 1="One!"
sayMe 2 = "Two!"
sayMe 3= "Three!"
sayMe 4 = "Four!"
sayMe 5 = "Five!"
sayMe x= "Not between 1 and 5"

addVectors :: (Double, Double) -> (Double, Double) -> (Double, Double)
addVectors a b = (fst a + fst b, snd a + snd b)

addVectors2 :: (Double, Double) -> (Double, Double) -> (Double, Double)
addVectors2 (x1,y1) (x2,y2) = (x1+x2, y1+y2)

--lastTest []= error "Empty List"
--lastTest (x:[]) = x
--lastTest (x:xs) = last xs

factors :: Int -> [Int]
factors n = [x|x <- [1..n], n `mod` x == 0]

prime :: Int -> Bool
prime n = factors n == [1,n]

{-
[1,3] == [1,3] True
[1,3,5,15] /= [1,15] False
-}

primesUpTo :: Int -> [Int]
primesUpTo n = [x|x<- [0..n], prime x]

fac :: Int -> Int
fac 0 = 1
fac n = n * fac(n-1)

fac' :: Int -> Int -> Int
fac' acc 0 = acc
fac' acc n = fac' (n * acc) (n-1)

reverse' :: [a] -> [a] -> [a]
reverse' [] acc =acc
reverse' (x:xs) acc = reverse' xs(x:acc)

headM :: [a] -> a
headM [] = error "Can't call head on an empty list, dummy!"
headM (x:_) = x

tell :: (Show a) => [a] -> String
tell [] = "The list is empty"
tell (x:[]) = "The list has one element:" ++ show x
tell (x:y:[]) = "The list has two elements: " ++ show x ++ " and " ++ show y
tell (x:y:_) = "This list is long. The fisrt two elements are " ++ show x ++ " and " ++ show y 

--toUpperStr :: String -> String
--toUpperStr [] = []
--toUpperStr (c:cs) = toUpper c : toUpperStr cs

firstLetter :: String -> String
firstLetter "" = "Empty string, whoops!"
firstLetter all@(x:xs) = "The first letter of " ++ all ++ " is " ++ [x]