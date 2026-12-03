import Data.Array (Array, assocs, bounds, listArray, (!))
import System.Environment (getArgs)

countSquares :: Array (Int, Int) Char -> Int
countSquares grid = length
    [ ()
    | ((r,c), '#') <- assocs grid
    , s <- [1 .. min (lr-r) (lc-c)]
    , grid ! (r,   c+s) == '#'
    , grid ! (r+s, c)   == '#'
    , grid ! (r+s, c+s) == '#'
    ]
  where
    (_, (lr, lc)) = bounds grid

countSkewedSquares :: Array (Int, Int) Char -> Int
countSkewedSquares grid = length
    [ ()
    | ((r,c), '#') <- assocs grid
    , right <- [1 .. min (lr-r)       (lc-c)]
    , down  <- [0 .. min (lr-r-right) (c-fc)]
    , grid ! (r+down,       c+right)      == '#'
    , grid ! (r+right,      c-down)       == '#'
    , grid ! (r+down+right, c+right-down) == '#'
    ]
  where
    ((_,fc), (lr,lc)) = bounds grid


fromLists :: [[a]] -> Array (Int, Int) a
fromLists [] = listArray ((0, 0), (-1, -1)) []
fromLists rrs@(r:_) =
    listArray ((0, 0), (length rrs - 1, length r - 1)) (concat rrs)

main :: IO ()
main = do
    args <- getArgs
    let filename = args !! 0
    contents <- readFile filename
    let grid = fromLists (lines contents) :: Array (Int, Int) Char
    print (countSquares grid)
    print (countSkewedSquares grid)
