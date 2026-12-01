import Data.List (group, sort, sortOn)
import System.Environment

main :: IO ()
main = do
    args <- getArgs
    let filename = args !! 0
    contents <- readFile filename
    let numbers = map read (lines contents) :: [Int]
    print (product (sorted reverse numbers))
    print (product (sorted id numbers))

sorted :: Ord a => ([a] -> [a]) -> [a] -> [a]
sorted func = take 3
            . func
            . map head
            . sortOn length
            . group
            . sort

