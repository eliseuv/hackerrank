-- # New Year Chaos
-- https://www.hackerrank.com/challenges/new-year-chaos

-- # Read Input string as a list of queues
readInput :: String -> [[Int]]
readInput str = loop input_lst []
    where
        input_lst = (map read) $ tail $ words $ str
        loop :: [Int] -> [[Int]] -> [[Int]]
        loop [] queue_lst = queue_lst
        loop (x:xs) queue_lst = loop (drop x xs) ((take x xs):queue_lst)

-- # Shearch for a given element in a list and maybe returns the index
elemIndex :: Eq a => a -> [a] -> Maybe Int
elemIndex = loop 0
    where
        loop :: Eq a => Int -> a -> [a] -> Maybe Int
        loop _ _ [] = Nothing
        loop i e (x:xs) =   if x == e
                            then Just i
                            else loop (i+1) e xs

-- # Delete element at a given index on a list
deleteAt :: Int -> [a] -> [a]
deleteAt i ls
  | i < 0 = ls
  | otherwise = go i ls
  where
    go 0 (_:xs) = xs
    go n (x:xs) = x : go (n-1) xs
    go _ []     = []

-- # Inserts an element at a given index on a list
insertAt :: Int -> a -> [a] -> [a]
insertAt i a ls
  | i < 0 = ls
  | otherwise = go i ls
  where
    go 0 xs     = a : xs
    go n (x:xs) = x : go (n-1) xs
    go _ []     = []

-- # Calculates Minimum number of bribes for the queue. Returns Nothing if not possible
minBribes :: [Int] -> Maybe Int
minBribes initial_queue = loop 0 n initial_queue
    where
        n = length initial_queue
        loop :: Int -> Int -> [Int] -> Maybe Int
        loop bribes 0 _ = Just bribes
        loop bribes person queue =  case person_position of
                                        Nothing         ->  Nothing
                                        Just position   ->  if new_bribes > 2
                                                            then Nothing
                                                            else loop (bribes+new_bribes) (person-1) new_queue
                                                                where
                                                                    new_bribes = person-(position+1)
                                                                    new_queue = (deleteAt position) $ (insertAt person person) $ queue
            where
                person_position = elemIndex person queue

-- # Prints result according to specifications
printArray :: [Maybe Int] -> String
printArray = concat . (map showMaybe) . reverse
    where
        showMaybe :: Maybe Int -> String
        showMaybe m_i = case m_i of
                            Just i  -> (show i)++"\n"
                            Nothing -> "Too chaotic\n"

solution :: String -> String
solution = printArray . (map minBribes) . readInput

main :: IO()
main = interact $ solution
--main = do print $ solution "2 5 2 1 5 3 4 5 2 5 1 3 4"