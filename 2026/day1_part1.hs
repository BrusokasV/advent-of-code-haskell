import System.IO
import Debug.Trace
import Data.List

getInput :: FilePath -> IO Int
getInput fp = do
        rf <- readFile fp
        let lns = map read (lines rf)
        let std = reverse $ sortOn snd $ countDiff lns
        return $ product $ map fst [std !! 0, std !! 1, std !! 2]

countSame :: [Int] -> [(Int, Int)]
countSame [] = []
countSame (x:xs) = (if (elem x (map fst (countSame xs))) then [ (fst y, (snd y) + 1) | y <- countSame xs, fst y == x ] else [(x, 1)]) ++ [ y | y <- countSame xs, fst y /= x ]

countDiff :: [Int] -> [(Int, Int)]
countDiff [] = []
countDiff (x:xs) = (x, 1 + (length [ x' | x' <- xs, x' == x ])) : countDiff [ x' | x' <- xs, x' /= x]

mySplit :: (Char -> Bool) -> String -> [String]
mySplit p s =  case dropWhile p s of
        "" -> []
        s1 -> w : mySplit p s2
             where (w, s2) = break p s1
