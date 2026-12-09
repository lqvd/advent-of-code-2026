
import System.Environment (getArgs)
import System.Exit (die)

data Colour = R | O | Y | G | B | V | In deriving (Eq, Show, Enum, Bounded)
type Barcode = [Colour]

toCol :: Char -> Colour
toCol 'r' = R
toCol 'o' = O
toCol 'y' = Y
toCol 'g' = G
toCol 'b' = B
toCol 'v' = V
toCol '?' = In
toCol ch  = error ("Unknown colour: " ++ show ch)

-- can probably be done much more elegantly!
minInstr :: Barcode -> Int
minInstr [] = 1
minInstr bc@(b:_) = search [b] [] [b] bc
    where
        search :: Barcode -> Barcode -> Barcode -> Barcode -> Int
        search pr _ _ [] = length pr
        search _ dpr [] bbs' = search dpr [] dpr bbs'
        search pr dpr (a':ac') (In:bs') = search pr (dpr ++ [a']) ac' bs'
        search pr dpr (In:ac') (b':bs') = search pr (dpr ++ [b']) ac' bs'
        search pr dpr (a':ac') (b':bs')
            | a' == b'  = search pr dpr' ac' bs'
            | otherwise = search pr' [] pr' bc
            where
                dpr' = dpr ++ [b']
                pr'  = take (length pr + 1) bc

stripLeading :: Barcode -> Barcode
stripLeading = dropWhile (== In)

main :: IO ()
main = do
    args <- getArgs
    let filename = args !! 0
    contents <- readFile filename
    let bcs = map stripLeading (map (map toCol) (lines contents)) :: [Barcode]
    let total = sum (map minInstr bcs)
    print total
    let combined = minInstr $ stripLeading (concatMap (map toCol) (lines contents))
    print combined