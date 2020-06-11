-- # Counting valleys
-- 
-- A valley is a sequence of consecutive steps below sea level, starting with a step down from sea level and ending with a step up to sea level.

-- For example, if Gary's path is [DDUUUUDD], he first enters a valley units deep.
-- Then he climbs out an up onto a mountain units high.
-- Finally, he returns to sea level and ends his hike. 

-- Sample Input
--8
--UDDDUDUU

-- Sample Output
--1

-- # Read input into list
readPath :: String -> String
readPath = concat . tail . words
-- @ readPath 8 UDDDUDUU
-- * "UDDDUDUU"

-- #
countValleys :: String -> Int
countValleys str = accumulateValleys 0 0 str
    where
        accumulateValleys :: Int -> Int -> String -> Int
        accumulateValleys valley_count _ [] = valley_count
        accumulateValleys valley_count level (x:xs) = accumulateValleys new_valley_count new_level (xs)
            where
                new_level = if x == 'D'
                            then level - 1
                            else if x == 'U'
                            then level + 1
                            else level
                new_valley_count =  if and [x == 'U',new_level == 0]
                                    then valley_count + 1
                                    else valley_count

solution :: String -> String
solution = show . countValleys . readPath

main :: IO()
main = interact $ solution
--main = do print $ (solution "8 UDDDUDUU")