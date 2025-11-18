-- import Data.List (intercalate)

-- main :: IO ()
-- main = do
--     let paths = [((0, 0), (0, 3)), ((0, 2), (2, 2)), ((2, 1), (4, 1)), ((4, 0), (4, 2)), ((4, 2), (5, 2)), ((2, 1), (2, 5)), ((1, 5), (4, 5))]
--     let maze = renderMaze paths
--     putStrLn $ "[\n" ++ intercalate ",\n" maze ++ "]"

-- renderMaze :: [((Integer, Integer), (Integer, Integer))] -> [String]
-- renderMaze paths = [ [if any (\p -> isInRange (x, y) p) paths then '#' else ' '
--                     | x <- [0..maxX] ]
--                   | y <- [0..maxY] ]
--   where
--     maxX = maximum [x2 | ((x1, _), (x2, _)) <- paths] :: Integer
--     maxY = maximum [y2 | ((_, y1), (_, y2)) <- paths] :: Integer

-- isInRange :: (Integer, Integer) -> ((Integer, Integer), (Integer, Integer)) -> Bool
-- isInRange (x, y) ((x1, y1), (x2, y2)) = x >= x1 && x <= x2 && y >= y1 && y <= y2

import Data.List (intercalate)

main :: IO ()
main = do
    let paths = [((0, 0), (0, 3)), ((0, 2), (2, 2)), ((2, 1), (4, 1)), ((4, 0), (4, 2)), ((4, 2), (5, 2)), ((2, 1), (2, 5)), ((1, 5), (4, 5))]
    let maze = renderMaze paths
    putStrLn $ "[\n" ++ intercalate ",\n" maze ++ "]"
--if the coordinate is within the range, then left a # symbol else it is empty
renderMaze :: [((Integer, Integer), (Integer, Integer))] -> [String]
renderMaze paths = [ [if any (\p -> isInRange (x, y) p) paths then '#' else ' '
                    | x <- [0..maxX] ] --list of row
                  | y <- [0..maxY] ] --list of column
  where
    maxX = maximum [x2 | ((x1, _), (x2, _)) <- paths] :: Integer
    maxY = maximum [y2 | ((_, y1), (_, y2)) <- paths] :: Integer

--check if the coordinates is within the range (if yes: True else False)
isInRange :: (Integer, Integer) -> ((Integer, Integer), (Integer, Integer)) -> Bool
isInRange (x, y) ((x1, y1), (x2, y2)) = x >= x1 && x <= x2 && y >= y1 && y <= y2