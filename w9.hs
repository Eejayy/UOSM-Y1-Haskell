import Data.Sequence (Seq(Empty))
-- /Users/eejaykiat/Haskell/w9.hs
composedFunction :: Int -> Int
composedFunction = id . (*2) . (+1)
--composedFucntion 3 will be (id ((3+1)*2)) = 8

applyTwice :: (a->a) -> a -> a 
applyTwice f x = f(f x)

result3 :: Int
result3 = applyTwice id 5

data Tree a = EmptyTree | Node a (Tree a) (Tree a) deriving (Show)

instance Functor Tree where
    fmap f EmptyTree = EmptyTree
    fmap f (Node x leftsub rightsub) =Node (f x) (fmap f leftsub)(fmap f rightsub)