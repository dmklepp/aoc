import Data.List (foldl')

main :: IO ()
main = do
    contents <- readFile "input.txt"
    let allLines = lines contents
    let password = getZeroes allLines
    print password
    

initialAcc :: (Int,Int)
initialAcc = (50, 0)

getZeroes :: [String] -> Int
getZeroes = snd . foldl' (getPosition) initialAcc 


getPosition :: (Int, Int) -> String -> (Int, Int)
getPosition acc ('L': num) = (result, newCount)
                      where 
                            result = (fst acc - read num) `mod` 100
                            newCount = snd acc + (fromEnum (result == 0)) 
getPosition acc ('R': num) = (result, newCount)
                      where
                            result = (fst acc + read num) `mod` 100
                            newCount = snd acc + (fromEnum (result == 0)) 

getPosition acc _ = acc
