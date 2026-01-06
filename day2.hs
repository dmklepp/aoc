import Data.List.Split (splitOn)

main :: IO ()
main = do
    contents <- readFile "day2input.txt"
    let ranges = splitOn "," contents
    let invalid = foldr (+) 0 [getInvalidPassword range | range <- ranges]
    print invalid
    


isInvalid :: String -> Bool
isInvalid s = (part1 == part2)
    where (part1, part2) = splitAt ((length s) `div` 2) s


getInvalidPassword :: String -> Int
getInvalidPassword str = repeatSum
    where
      [startStr, endStr] = splitOn "-" str
      start :: Int = read startStr
      end :: Int = read endStr
      nums = [show num | num <- [start..end], ((length (show num)) `mod` 2) == 0]
      repeats = map (\x -> read x) $ filter isInvalid nums
      repeatSum = foldr (+) 0 repeats

-- getInvalidPasswordN :: String -> Int
-- getInvalidPasswordN str = repeatSum
--     where
--       [startStr, endStr] = splitOn "-" str
--       start :: Int = read startStr
--       end :: Int = read endStr
--       nums = [show num | num <- [start..end]]
--       repeats = map (\x -> read x) $ filter [n , [1..(length )]]
--       repeatSum = foldr (+) 0 repeats

getDivisors :: String -> [Int]
getDivisors s = [n | n <- [1..(len `div` 2)], 0 == len `mod` n]
  where
    len = length s

isInvalidN :: String -> Int -> Bool
isInvalidN str n = repeats == str
      where
        num = (length str) `div` n
        repeats = concat $ replicate num (take n str)

