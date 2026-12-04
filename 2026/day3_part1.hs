import System.IO
import Debug.Trace

getInput :: FilePath -> IO Int
getInput fp = do
        rf <- readFile fp
        let lns = lines rf
        let grid = preprocessGrid lns 0
        return $ processGrid grid

preprocessGrid :: [String] -> Int -> [(Int, Int)]
preprocessGrid [] _ = []
preprocessGrid (x:xs) r = [ (r, snd c) | c <- zip x [0..(length x)], fst c == '#' ] ++ preprocessGrid xs (r + 1)

processGrid :: [(Int, Int)] -> Int
processGrid grid = let
        pairs = [ (x, y) | x <- grid, y <- grid, x /= y, x < y, fst x == fst y ]
    in
        sum $ map (isSquare grid) pairs

isSquare :: [(Int, Int)] -> ((Int, Int), (Int, Int)) -> Int
isSquare grid ((r1, c1), (r2, c2)) = let
        r3 = r1 + (c2 - c1)
        c3 = c1 - (r2 - r1)
        r4 = r2 + (c2 - c1)
        c4 = c2 - (r2 - r1)
        e_3 = elem (r3, c3) grid
        e_4 = elem (r4, c4) grid
    in
        if e_3 && e_4 then 1 else 0

mySplit :: (Char -> Bool) -> String -> [String]
mySplit p s =  case dropWhile p s of
        "" -> []
        s1 -> w : mySplit p s2
             where (w, s2) = break p s1
