import Data.List (foldl')

main :: IO ()
main = do
    contents <- readFile "input.txt"
    print . getZeroes . lines $ contents

initialAcc :: (Int, Int)
initialAcc = (50, 0)

getZeroes :: [String] -> Int
getZeroes = snd . foldl' getPosition initialAcc 

getPosition :: (Int, Int) -> String -> (Int, Int)
getPosition (pos, count) (dir:numStr) = (newPos, count + hits)
  where
    val = read numStr
    (newPos, hits)
      | dir == 'R' = ((pos + val) `mod` 100, (pos + val) `div` 100 - pos `div` 100)
      -- For Left, we subtract 1 before dividing to handle the 0->99 boundary correctly
      | otherwise  = ((pos - val) `mod` 100, (pos - 1) `div` 100 - (pos - val - 1) `div` 100)
getPosition acc _ = acc
