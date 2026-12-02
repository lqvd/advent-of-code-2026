import Data.Char (toLower)
import Data.List (sortOn)
import Data.Ord (Down(..))
import System.Environment (getArgs)

data Colour = R | O | Y | G | B | V deriving (Eq, Show, Enum, Bounded)

maxdist :: Int
maxdist = fromEnum (maxBound :: Colour) + 1

toCol :: Char -> Colour
toCol 'r' = R
toCol 'o' = O
toCol 'y' = Y
toCol 'g' = G
toCol 'b' = B
toCol 'v' = V
toCol ch  = error ("Unknown colour: " ++ show ch)

dist :: Colour -> Colour -> Int
dist from to
    | from == to = maxdist
    | otherwise  = (fromEnum to - fromEnum from) `mod` maxdist

solve :: [Colour] -> Int
solve (w1:w2:rest) = dist w1 w2 + solve (w2:rest)
solve _            = 0

main :: IO ()
main = do
    args <- getArgs
    let filename = args !! 0
    contents <- readFile filename
    let waypoints = R :  map toCol (takeWhile (`notElem` "\r\n") contents)
    print (solve waypoints)
    print (solve (sortOn (Down . dist R) waypoints))