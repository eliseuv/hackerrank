-- # 2D Array
-- https://www.hackerrank.com/challenges/2d-array

-- # Splits a list into chunks of fixed lenght
chunksOf :: Int -> [a] -> [[a]]
chunksOf 0 _ = []
chunksOf _ [] = []
chunksOf n lst = (fst splitted) : (chunksOf n (snd splitted))
    where
        splitted = splitAt n lst
-- @ chunksOf 2 [0,1,2,3,4,5]
-- * [[0,1],[2,3],[4,5]]

readMatrix :: Int -> String -> [[Int]]
readMatrix n str = chunksOf n ((map read) $ words $ str)

solution :: String -> String
solution = show . (readMatrix 6)

main :: IO()
--main = interact $ solution
main = do print $ solution "1 1 1 0 0 0 0 1 0 0 0 0 1 1 1 0 0 0 0 0 2 4 4 0 0 0 0 2 0 0 0 0 1 2 4 0"