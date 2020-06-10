-- # Compare triplets
-- Basically we need to read 2 triplets of integers from stdin and output a pair of integers with number of times each triplet had the larger value

-- Sample Input 1
-- 17 28 30
-- 99 16 8

-- Sample Output 1
-- 2 1

-- # Read input into list
readIntoList :: Read a => String -> [a]
readIntoList = (map read) . words

-- # Split at function
-- - splitAt :: Int -> [a] -> ([a], [a])
-- @ splitAt 3 [0,1,2,3,4,5]
-- * ([0,1,2],[3,4,5])

-- # Compare elementwise two lists in a pair
compareLists :: Ord a => (a -> a -> Bool) -> ([a],[a]) -> [Bool]
compareLists cmp = uncurry (zipWith cmp)

-- # Fold left
-- - foldl :: Foldable t => (b -> a -> b) -> b -> t a -> b

-- # Count number of Trues in a boolean list
countTrue :: [Bool] -> Int
countTrue = foldl (\n b -> if b then n+1 else n) 0

--(compareLists (<)) . (splitAt 3) . readIntoList