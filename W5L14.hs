
{-}
data Answer = Yes | No | Unknown
answers :: [Answer]
answers = [Yes, No, Unknown]

flip :: Answer -> Answer
flip Yes = No
flip No = Yes
flip Unknown = Unknown
-}

{-}
class Shape a where
    area :: a -> Double --variable 1
    perimeter :: a -> Double --variable 2

data Rectangle  = Rectangle Double Double 
--Rectangle Float Float Float Float
--data: a function to define a new data type
-- Rectangle before '=' : denote the type which is Bool
-- Rectangle after '=' : value constructor
--Bool type can have a value of True / False, both type & values should be capital cased

instance Shape Rectangle where
    --Instance of Shape type class for Rectangle, implement area & perimeter fucntions
    area (Rectangle width height) = width * height
    perimeter (Rectangle width height) = 2 * (width + height)

data Circle = Circle Double
--define a new data type

instance Shape Circle where
    area (Circle radius) = pi * radius * radius
    perimeter (Circle radius) = 2 * pi * radius

main :: IO ()
main = do
    let rect = Rectangle 5.0 3.0
    let circ = Circle 4.0
    putStrLn "Area and Perimeter of a Rectangle:"
    putStrLn $ "Area: " ++ show (area rect)
    putStrLn $ "Perimeter: " ++ show (perimeter rect)
    putStrLn  "\nArea and Perimeter of a Circle:"
    putStrLn $ "Area: " ++ show (area circ)
    putStrLn $ "Perimeter: " ++ show (perimeter circ)
-}


--define a class named Greeter
class Greeter a where
    greet :: a -> String

--create a data type for a Person
data Person = Person String

--create an instance for the Person data type
instance Greeter Person where
    greet (Person name) = "Hello, I am " ++ name ++ "."

--create a data type for an animal
data Animal = Animal String

--create an instance for the Animal data type
instance Greeter Animal where
    greet (Animal species) = "Hello, I am a " ++ species ++ "."

main :: IO()
main = do
    let person = Person "Zeeshan"
    let animal = Animal "Dog"
    putStrLn (greet person)
    putStrLn (greet animal)