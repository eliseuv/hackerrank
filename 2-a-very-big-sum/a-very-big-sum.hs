-- # A very big sum
-- Given an array of integers, find the sum of its elements.
-- The result extrapolates 32 bit integers.
-- The solution of 1-simple-array-sum works for this one because Haskell has abitrary precision integer type Integer as well as the fixed precision integer type Int.

-- Solution due to Tsoding (https://www.youtube.com/channel/UCEbYhDd6c6vngsF5PQpFVWg)

-- # Read into list rejecting the first element
readIntoList' :: Read a => String -> [a]
readIntoList' str = ((map read) . tail . words) str
-- @ readIntoList' "0 1 2" :: [Int]
-- * [1,2]

-- # Sum numbers given as String (rejecting the first element)
printSum' :: String -> String
printSum' str = (show . sum . readIntoList') str
-- @ printSum "0 1 2"
-- * "3"

main = interact $ printSum'