-- import Distribution.Simple.Utils (xargs)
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