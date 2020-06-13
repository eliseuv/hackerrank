-- # New Year Chaos
-- https://www.hackerrank.com/challenges/new-year-chaos

readInput :: String -> [[Int]]
readInput str = recursiveRead input_lst []
    where
        input_lst = (map read) $ tail $ words $ str
        recursiveRead :: [Int] -> [[Int]] -> [[Int]]
        recursiveRead [] queue_lst = queue_lst
        recursiveRead (x:xs) queue_lst = recursiveRead (drop x xs) ((take x xs):queue_lst)

elemIndex :: Eq a => a -> [a] -> Maybe Int
elemIndex = loop 0
    where
        loop :: Eq a => Int -> a -> [a] -> Maybe Int
        loop _ _ [] = Nothing
        loop i e (x:xs) =   if x == e
                            then Just i
                            else loop (i+1) e xs

deleteAt :: Int -> [a] -> [a]
deleteAt i ls
  | i < 0 = ls
  | otherwise = go i ls
  where
    go 0 (_:xs) = xs
    go n (x:xs) = x : go (n-1) xs
    go _ []     = []

insertAt :: Int -> a -> [a] -> [a]
insertAt i a ls
  | i < 0 = ls
  | otherwise = go i ls
  where
    go 0 xs     = a : xs
    go n (x:xs) = x : go (n-1) xs
    go _ []     = []

moveElem :: Maybe Int -> Int -> [Int] -> [Int]
moveElem Nothing _ lst = lst
moveElem (Just i) j lst =  if (or [i >= n,j >= n,i == j])
                    then lst
                    else new_lst
    where
        n = length lst
        new_lst =   if (i < j)
                    then (deleteAt i) $ (insertAt j i) $ lst
                    else (deleteAt j) $ (insertAt i j) $ lst

minBribes :: [Int] -> Maybe Int
minBribes initial_queue = loop 0 n initial_queue
    where
        n = length initial_queue
        loop :: Maybe Int -> Int -> [Int] -> Maybe Int
        loop Nothing _ _ = Nothing
        loop (Just bribes) 0 _ = Just bribes
        loop (Just bribes) p queue = if new_bribes > 2
                                        then Nothing
                                        else loop ((Just bribes)+new_bribes) (p-1) new_queue
            where
                new_bribes = p_pos + (Just (1 - p))
                new_queue = moveElem p_pos (p-1) queue
                    where
                        p_pos = elemIndex p queue

printArray :: [Maybe Int] -> String
printArray = unwords . (map show)

solution :: String -> String
solution = printArray . (map minBribes) . readInput

main :: IO()
--main = interact $ solution
main = do print $ solution "2 5 2 1 5 3 4 5 2 5 1 3 4"