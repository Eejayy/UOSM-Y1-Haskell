-- import qualified Data.Map as Map
-- import qualified Data.Set as Set
-- import Data.List (foldl')

-- type Point = (Integer, Integer)
-- type Path = (Point, Point)
-- type Graph = Map.Map Point (Set.Set Point)

-- -- Add a path to the graph
-- addPathToGraph :: Graph -> Path -> Graph
-- addPathToGraph graph ((x1, y1), (x2, y2))
--   | x1 == x2 = foldl' (\acc y -> connectPointsInGraph acc (x1, y) (x1, y + 1)) graph [min y1 y2 .. max y1 y2 - 1]
--   | y1 == y2 = foldl' (\acc x -> connectPointsInGraph acc (x, y1) (x + 1, y1)) graph [min x1 x2 .. max x1 x2 - 1]
--   | otherwise = graph

-- -- Connect two points in the graph
-- connectPointsInGraph :: Graph -> Point -> Point -> Graph
-- connectPointsInGraph graph pt1 pt2 =
--   let graphWithPt1 = Map.insertWith Set.union pt1 (Set.singleton pt2) graph
--       graphWithPt2 = Map.insertWith Set.union pt2 (Set.singleton pt1) graphWithPt1
--   in graphWithPt2

-- -- Depth-First Search to check for connectedness
-- dfsForConnected :: Set.Set Point -> Point -> Graph -> Set.Set Point
-- dfsForConnected visited pt graph =
--   case Map.lookup pt graph of
--     Nothing -> visited
--     Just neighbors ->
--       let unvisitedNeighbors = Set.difference neighbors visited
--           newVisited = Set.insert pt visited
--       in foldl' (\acc neighbor -> dfsForConnected acc neighbor graph) newVisited unvisitedNeighbors

-- -- Check if the graph is connected
-- connected :: Graph -> Bool
-- connected graph =
--   let start = head (Map.keys graph)
--       visited = dfsForConnected Set.empty start graph
--   in Set.size visited == Map.size graph

-- -- Example usage:
-- maze1 :: [Path]
-- maze1 = [((0,1),(1,1)), ((0,3),(1,3)), ((1,1),(1,3)), ((1,3),(1,5)), ((1,2),(3,2)), ((1,5),(3,5)), ((5,2),(5,4))]

-- maze2 :: [Path]
-- maze2 = [((0,1),(1,1)), ((0,3),(1,3)), ((1,1),(1,3)), ((1,3),(1,5)), ((1,2),(3,2)), ((1,5),(3,5)), ((3,2),(3,4))] 

-- main :: IO ()
-- main = do
--   let graph1 = foldl' addPathToGraph Map.empty maze1
--       graph2 = foldl' addPathToGraph Map.empty maze2
--   putStrLn $ "Maze 1 is connected: " ++ show (connected graph1)
--   putStrLn $ "Maze 2 is connected: " ++ show (connected graph2)

import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (foldl')

type Point = (Integer, Integer)
type Path = (Point, Point)
type Graph = Map.Map Point (Set.Set Point)

-- Add a path to the graph
addPathToGraph :: Graph -> Path -> Graph
addPathToGraph graph ((x1, y1), (x2, y2))
  | x1 == x2 = foldl' (\acc y -> connectPointsInGraph acc (x1, y) (x1, y + 1)) graph [min y1 y2 .. max y1 y2 - 1]
  | y1 == y2 = foldl' (\acc x -> connectPointsInGraph acc (x, y1) (x + 1, y1)) graph [min x1 x2 .. max x1 x2 - 1]
  | otherwise = graph

-- Connect two points in the graph
connectPointsInGraph :: Graph -> Point -> Point -> Graph
connectPointsInGraph graph pt1 pt2 =
  let graphWithPt1 = Map.insertWith Set.union pt1 (Set.singleton pt2) graph
      graphWithPt2 = Map.insertWith Set.union pt2 (Set.singleton pt1) graphWithPt1
  in graphWithPt2

-- Depth-First Search to check for connectedness
dfsForConnected :: Set.Set Point -> Point -> Graph -> Set.Set Point
dfsForConnected visited pt graph =
  case Map.lookup pt graph of
    Nothing -> visited
    Just neighbors ->
      let unvisitedNeighbors = Set.difference neighbors visited
          newVisited = Set.insert pt visited
      in foldl' (\acc neighbor -> dfsForConnected acc neighbor graph) newVisited unvisitedNeighbors

-- Check if the graph is connected
connected :: Graph -> Bool
connected graph =
  let start = head (Map.keys graph)
      visited = dfsForConnected Set.empty start graph
  in Set.size visited == Map.size graph

-- Example usage:
maze1 :: [Path]
maze1 = [((0,0),(0,3)), ((0,2),(2,2)), ((2,1),(4,1)),
         ((4,0),(4,2)), ((4,2),(5,2)), ((2,1),(2,5)),
         ((1,5),(4,5))]

maze2 :: [Path]
maze2 = [((0,0),(0,3)), ((0,2),(2,2)), ((2,1),(4,1)),
         ((4,0),(4,2)), ((4,2),(5,2)), ((2,1),(2,5)),
         ((3,5),(5,5))]

main :: IO ()
main = do
  let graph1 = foldl' addPathToGraph Map.empty maze1
      graph2 = foldl' addPathToGraph Map.empty maze2
  
  putStrLn $ "Maze 1 path is: " ++ show maze1
  putStrLn $ "Maze 1 is connected: " ++ show (connected graph1)
  putStrLn $ "Maze w2 path is: " ++ show maze2
  putStrLn $ "Maze 2 is connected: " ++ show (connected graph2)