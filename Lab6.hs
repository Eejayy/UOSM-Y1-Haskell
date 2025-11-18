import Data.Graph
import GHC.Data.Graph.UnVar (neighbors)

--6️⃣LAB66️⃣ (Graph, Tree)----------------------------------------------------------------
--Q61: Directed Graph--
--Nodes are numbered as Ints from 0 to 1000
--There is an edge from every even numbered node (<1000) N to node (N+1)
--There is an edge from every odd numbered node N to the node (N div 5)
evenedges = [(n, n+1) | n <- [0,2..990]]
oddedges = [(n, n `div` 5) | n <- [1,3..999]]

graph61 = buildG (0,1000) (evenedges ++ oddedges)
--buidG: used to construct the graph 'graph61'
isReachable :: Int -> Int -> Bool
isReachable n m = m `elem` (reachable graph61 n)
--reachable: function which return the list of nodes reachable
            --from a given source node - 'n'
            -- m `elem`: check there is a path reachable from node 'n'
            --if a path from node 'n' to 'm' -> true

main61 = do
    putStrLn "Checking reachability between node: "
    let startNode1 = 2
        endNode1 = 9

    let startNode2 = 4
        endNode2 = 5
        
    putStrLn $ "Is node " ++ show endNode1 ++ " reachable from Node " ++ show startNode1 ++ "?"
    let result = isReachable startNode1 endNode1 
    putStrLn $ if result then "Yes" else "No"
    
    putStrLn $ "Is node " ++ show endNode2 ++ " reachable from Node " ++ show startNode2 ++ "?"
    let result2 = isReachable startNode2 endNode2 
    putStrLn $ if result2 then "Yes" else "No"

--Q62: Cyclic Dependencies --
data GGraph a = GNode a (GGraph a) deriving Show

mkGraph :: [(a, Int)] -> [GGraph a]
            --Value of type 'a', index
mkGraph table = table'
    where --table' :: [GGraph a]
    table' = map (\ (x,n) -> GNode x (table' !! n)) table

table = merge evenedges oddedges
    where merge (x:xs) ys = x : (merge ys xs)
          merge [] ys = ys
        
graphCD = mkGraph table

nextNode :: GGraph a -> GGraph a
nextNode (GNode a g) = g 

nodeID :: GGraph a -> a
nodeID (GNode v g) = v 

--DFS traversal
isReachableCD :: Int -> Int -> Bool
isReachableCD n m = isReachableCD' (graphCD !! n) m []
    where 
        isReachableCD' node m visited 
            | (nodeID node) == m = True
            | elem (nodeID node) visited = False
            | otherwise = isReachableCD' (nextNode node) m ((nodeID node) : visited)

main62 = do
    putStrLn "Cyclic Graph Example:"
    putStrLn $ "Is there a path from node 1 to node 5? " ++ show (isReachableCD 1 5)
    putStrLn $ "Is there a path from node 1 to node 0? " ++ show (isReachableCD 1 0)

--Q63: --
--Reason by induction on List x
--Base case,  xs is []
-- [] ++ []
-- = [] by definition ->

--Inductive case, supporse xs ++ []=xs
--(x:Xs) ++ []
    -- = x : (xs ++ []) by definition ->
    -- = x : xs by the inductive hypothesis

--Reason by induction on List x
--Base case, xs is []
--[] ++ (ys ++ zs)
--  = ys ++ zs by definition ->
--  = ([] ++ ys) ++ zs by definition <-

--Indecutive case, suppose xs ++ (ys ++ zs) = (xs + ys) ++ zs
-- (x:xs) ++ (y:zs)
--  = x : (xs ++ (ys ++ zs)) by definition ->
--  = x : ((xs ++ ys) ++ zs) by inductive hypothesis
--  = (x : (xs ++ ys)) ++ zs by definition <-
--  = ((x:xs) ++ ys) ++ zs   by definition <-

--Q64 --
-- data Node64 a b = 
--     Node64 {id :: a, datum :: b, adjacent :: [a]} deriving Show

-- data Graph64 a b = Graph64 [Node64 a b] deriving Show
-- -- a more efficient version should be based on Data.Array

-- graph_lookup :: (Eq a) => Graph64 a b -> Maybe (Node64 a b)
-- graph_lookup (Graph64 []) id = Nothing
-- graph_lookup (Graph64 ((Node64 i d a) : xs)) id = 
--     if i==id then Just (Node64 i d a)
--     else graph_lookup (Graph64 xs) id

-- adjacents :: Eq a => Graph64 a b -> a -> a -> Bool
-- adjacents g i j = case graph_lookup g i of
--     Nothing -> False
--     Just (Node64 _ _ adj) -> j `elem` adj 

-- instance Functor (Node64 a) where
--     fmap f (Node64 i d a) = Node64 i (f d) a

-- instance Functor (Graph64 a) where
--     fmap f (Graph64 nodes) = Graph64 $ fmap (\x -> fmap f x) nodes

--Q65: Acyclic Graph -- 
type Node65 = Char
type AGraph = [(Node65, [Node65])]

acyclicPaths :: AGraph -> Node65 -> Node65 -> [[Node65]]
acyclicPaths graph start end = findPaths start end [] []
    where
        findPaths :: Node65 -> Node65 -> [Node65] -> [Node65] -> [[Node65]]
        findPaths current target path visited
            | current == target = [path ++ [current]]
            | otherwise = do
                neighbor <- getNeighbors current
                if neighbor `notElem` visited
                    then findPaths neighbor target (path ++ [current]) (visited ++ [current])
                    else []
        
        getNeighbors :: Node65 -> [Node65]
        getNeighbors node = case lookup node graph of
            Just neighbors -> neighbors
            Nothing -> []

exampleGraph :: AGraph
exampleGraph = 
    [
    ('A', ['B', 'C']),
    ('B', ['D']),
    ('C', ['D']),
    ('D', ['E']),
    ('E', ['F']),
    ('F', ['B', 'G']),
    ('G', ['B', 'H']),
    ('H', ['E'])
    ]

main65 = do 
    let startNode = 'A'
    let endNode = 'E'
    let result = acyclicPaths exampleGraph startNode endNode
    putStrLn $ "Acyclic paths from " ++ show startNode 
        ++ " to " ++ show endNode ++ ": " ++ show result

--Q66: Prove Functor Law --
--
-- Functor Law 1 for Maybe
-- fmap id Nothing = Nothing = id Nothing
-- fmap id (Just x) = Just (id x) = Just x = id (Just x)
-- Hence fmap id = id
-- Functor Law 2 for Maybe
-- fmap (f . g) Nothing
-- = Nothing
-- = fmap f Nothing
-- = fmap f (fmap g Nothing)
-- = (fmap f . fmap g) Nothing
-- fmap (f . g) (Just x)
-- = Just ((f . g) x)
-- = Just (f (g x))
-- = fmap f (Just g x)
-- = fmap f (fmap g (Just x))
-- = (fmap f . fmap g ) (Just x)
-- Hence fmap (f.g) = (fmap f).(fmap g)
-- Functor Law 1 for Tree
-- Reason by induction on the Tree
-- Base Case
-- fmap id (Leaf x) = Leaf (id x) = (Leaf x) = id (Leaf x)
-- Inductive Case, suppose (fmap id l) = id l and fmap id r = id r
-- fmap id (Node l r)
-- = Node (fmap id l) (fmap id r))
-- = Node (id l) (id r)
-- = Node l r
-- = Id (Node l r)
-- Functor Law 2 for Tree
-- Reason by induction on the Tree
-- Base Case
-- fmap (f.g) (Leaf x)
-- = Leaf (f.g x)
-- = Leaf (f (g x))
-- = fmap f (Leaf (g x))
-- = fmap f (fmap g (Leaf x))
-- = (fmap f) . (fmap g) (Leaf x)
-- Inductive Case, suppose
-- fmap (f.g) l = (fmap f) . (fmap g) l and
-- fmap (f.g) r = (fmap f) . (fmap g) r then
-- fmap (f.g) (Node l r)
-- = Node (fmap (f.g) l) (fmap (f.g) r)
-- = Node ((fmap f) . (fmap g) l ) ((fmap f).(fmap g) r)
-- = Node ((fmap f) (fmap g l)) ( (fmap f) (fmap g r) )
-- = fmap f (Node (fmap g l) (fmap g r))
-- = fmap f ( fmap g ( Node l r ))
-- = (fmap f).(fmap g) (Node l r)
-- Hence fmap f.g = fmap f . fmap g

--Q67 --
-- -- 1 + ( 2 * 3)
-- redexes : 2 * 3 inner/outermost
-- (1 + 2) * ( 2 + 3)
-- redexes : 1 + 2 and 2 + 3 both inner/outermost
-- fst (1 + 2, 2 + 3)
-- redexes : fst ( n , _) outer and 1 + 2 inner and 2 + 3 inner
-- ( \x -> 1 + x) (2 * 3)
-- redexes ( \x . ..) (n) outer and 2 * 3 in

--Q68--
mult = \x -> ( \y -> x * y)
-- mult (mult 3 4) 5
-- --> (\x -> ( \y -> x * y)) (mult 3 4) 5
-- --> ( \y -> (mult 3 4) * y) 5
-- --> (mult 3 4) * 5
-- --> ((\x -> (\y -> x * y)) 3 4) * 5
-- --> ((\y -> 3 * y) 4) * 5
-- --> (3*4)*5
-- --> 12 * 5
-- --> 60