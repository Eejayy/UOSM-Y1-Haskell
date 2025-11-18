-- /Users/eejaykiat/Haskell/c2q1.hs
-- import Data.List (foldl')
-- import qualified Data.Text.Internal.Fusion.Size
type Pos = (Int, Int)
data Side = North | East | South | West deriving (Show, Eq, Ord)
type EdgePos = (Side, Int)
type Atoms = [Pos]
type Interactions = [(EdgePos, Marking)]
data Marking = Absorb | Reflect | Path EdgePos deriving (Show, Eq)

moveSouthNorth :: EdgePos -> Pos -> Atoms -> Int -> Int -> (EdgePos,Marking) --Int: Grid size & direction (+1 /-1)
moveSouthNorth entryPt (x,y) atoms gridN dir --give variable
    | (x, y+dir) `elem` atoms = (entryPt, Absorb) -- if its next step has atom then it belongs to absorb
    | (x, y) `elem` atoms = (entryPt, Absorb) --if current step has atom then absorb
    -- if the is an atom whether in left or right AND if the entry point is South and y is at the gird 9 means reflection happens
    -- if the is an atom whether in left or right AND if the entry point is North and y is at the gird 0 means reflection happens
    | (changeToRight||changeToLeft) && ((fst entryPt == South && y > gridN) || (fst entryPt == North && y <1)) = (entryPt,Reflect)
    | changeToLeft && changeToRight = (entryPt, Reflect)
    | (y+dir > gridN) && (dir == 1) = (entryPt, Path (South, x))
    | (y-dir <= 0) && (dir == -1) = (entryPt, Path (North, x))
    | changeToRight = moveEastWest entryPt (x+1,y) atoms gridN 1
    | changeToLeft = moveEastWest entryPt (x-1,y) atoms gridN (-1)
    | otherwise = moveSouthNorth entryPt (x,y+dir) atoms gridN dir
        where
            changeToRight = (x-1, y+dir) `elem` atoms --if there is an atom in left, then move right to avoid
            changeToLeft = (x+1, y+dir) `elem` atoms -- if there is an atom in right, then move left to avoid


moveEastWest :: EdgePos -> Pos -> Atoms -> Int -> Int -> (EdgePos,Marking) --Int: size & direction (+1 /-1)
moveEastWest entryPt (x,y) atoms gridN dir
    | (x+dir, y) `elem` atoms = (entryPt, Absorb)
    | (x, y) `elem` atoms = (entryPt, Absorb)
    | (changeToDown||changeToUp) &&((fst entryPt == West && x > gridN) || (fst entryPt == East && x <1)) =(entryPt,Reflect)
    | changeToDown && changeToUp = (entryPt, Reflect)
    -- | outOfBoundary = (entryPt, Path (fst entryPt, x))
    | (x+dir > gridN) && (dir == 1) = (entryPt, Path (East, y)) --if current state's next one is out of boundary, then we should stop it alr
    | (x-dir <= 0) && (dir == -1) = (entryPt, Path (West, y))
    | changeToUp = moveSouthNorth entryPt (x,y-1) atoms gridN (-1) --go to south direction
    | changeToDown = moveSouthNorth entryPt (x,y+1) atoms gridN 1
    | otherwise = moveEastWest entryPt (x+dir,y) atoms gridN dir
    where
        -- outOfBoundary = (fst entryPt == West && x + dir > gridN) || (fst entryPt == East && x - dir <= 0)
        changeToUp = (x+dir, y+1) `elem` atoms
        changeToDown = (x+dir, y-1) `elem` atoms

calcBBInteractions ::Int -> Atoms -> Interactions
calcBBInteractions gridN atomsList =
    [moveSouthNorth (North, indexes) (indexes,0) atomsList gridN 1 | indexes <- [1..gridN]] ++
    [moveEastWest (East, indexes) (gridN+1, indexes) atomsList gridN (-1) |indexes <- [1..gridN]] ++
    [moveSouthNorth (South, indexes) (indexes, gridN+1) atomsList gridN (-1) | indexes <- [1..gridN]] ++
    [moveEastWest (West, indexes) (0,indexes) atomsList gridN 1 | indexes <- [1..gridN]]
    --(Notrh, position): start point , position

-- Extract the first item (integer) from each tuple using map & get the max boundary of the grid
getGridSize :: Interactions -> Int
getGridSize input =
    let entryPosInt = map (\(edgePos, _) -> case edgePos of (_, val) -> val) input
        maxSize = maximum entryPosInt
    in maxSize

--Generate 8x8=64 atoms at every positions
getEveryPos :: Int -> [Pos]
getEveryPos maxSize =
    [(x,y) | x <- [1..maxSize], y <- [1..maxSize]]

--Use the position to do combination -> to find possible ways of atoms
-- Use the position to generate combinations of atoms
getAtomsComb :: Int -> [Pos] -> [[Pos]]
getAtomsComb 0 _ = [[]]
getAtomsComb _ [] = []
getAtomsComb n (x:xs) = map (x:) (getAtomsComb (n-1) xs) ++ getAtomsComb n xs

solveBB2 :: Int -> Interactions -> [Atoms]
solveBB2 atomsAmount input = do
    let maxSize = getGridSize input --8 = get the boundary x=8, y=8
        atomsAtEveryPos = getEveryPos maxSize -- [(1,1),(1,2),...(8,8)] = 64 positions
        atomsComb = getAtomsComb atomsAmount atomsAtEveryPos -- [[(1,1),(2,1),(3,1),(4,1)],[(1,2),(2,2),(3,2),(4,2)], []...]
    -- let possibleInteractions = checkEveryComb atomsComb input
        filteredAtoms = concat $ filter (\x -> calcBBInteractions maxSize x == input) atomsComb
    return filteredAtoms

-- solveBB2 :: Int -> Interactions -> [Atoms]
-- solveBB2 atomsAmount input = do
--     let maxSize = getGridSize input
--         atomsAtEveryPos = getEveryPos maxSize
--         atomsComb = getAtomsComb atomsAmount atomsAtEveryPos
--         -- filteredAtoms = concat [atoms | atoms <- atomsComb, input `isSubsetOf` calcBBInteractions maxSize atoms]
--         filteredAtoms = concat $ filter (\x -> all (`elem` calcBBInteractions maxSize x) input) atomsComb
--     return filteredAtoms

 -- !!!!!!----IS SUBSET OF ------!!!!!!
-- solveBB2 :: Int -> Interactions -> [Atoms]
-- solveBB2 atomsAmount input = do
--     let maxSize = getGridSize input
--         atomsAtEveryPos = getEveryPos maxSize
--         atomsComb = getAtomsComb atomsAmount atomsAtEveryPos
--         filteredAtoms = concatMap (\atoms -> [atoms | input `isSubsetOf` (calcBBInteractions maxSize atoms)]) atomsComb
--     return filteredAtoms

--checking if the input is the subset of the output
solveBB :: Int -> Interactions -> [Atoms]
solveBB atomsAmount input = [atoms | atoms <- atomsComb, input `isSubsetOf` (calcBBInteractions maxSize atoms)]
  where
    maxSize = getGridSize input
    atomsAtEveryPos = getEveryPos maxSize
    atomsComb = getAtomsComb atomsAmount atomsAtEveryPos
    

--this is more slower 251 sec--
-- solveBB :: Int -> Interactions -> [Atoms]
-- solveBB atomsAmount input =
--     let maxSize = getGridSize input
--         atomsAtEveryPos = getEveryPos maxSize
--         atomsComb = getAtomsComb atomsAmount atomsAtEveryPos
--     in filter (\atoms -> input `isSubsetOf` calcBBInteractions maxSize atoms) atomsComb

-- Helper function to check if a list is a subset of another list
isSubsetOf :: Eq a => [a] -> [a] -> Bool
isSubsetOf [] _ = True
isSubsetOf (x:xs) ys = x `elem` ys && isSubsetOf xs ys

main :: IO()
main = do
    --atomsList ::[(Int,Int)]
    let atomsList = [(2,3),(7,3),(4,6),(7,8)]
    --gridN :: Int
    let gridN = 8

    -- let interactions = calcBBInteractions gridN atomsList
    -- print $ "C1 - Interactions: " ++ show interactions
    -- let atomsAmount = 4
    -- -- let result = solveBB2 atomsAmount interactions
    -- let result2 = solveBB2 (length atomsList) [((North,1),Path (West,2)),((West,8),Absorb)]
    -- print $ "C2- Atoms: " ++ show result2

    let incompleteIntrt = calcBBInteractions 4 [(2,2), (3,2)]
    print $ "C1 - Interactions: " ++ show incompleteIntrt
    let resultIncomplete = solveBB2 2 [((North,1),Path (West,1)),((East,4),Path (West,4)),((South,2),Absorb),((West,2),Absorb)]
    print $ "C2- Atoms: " ++ show resultIncomplete