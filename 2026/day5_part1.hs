import System.IO
import Data.Set
import Debug.Trace

getInput :: FilePath -> IO Int
getInput fp = do
        rf <- readFile fp
        let lns = lines rf
        let buttons = mySplit (' ' ==) (head lns)
        let combinations = [ [x] | x <- buttons ] ++ [ [x, y] | x <- buttons, y <- buttons ] ++ [ [x, y, z] | x <- buttons, y <- buttons, z <- buttons ]
        let revcomb = Prelude.map reverse combinations
        return $ sum $ toList (fromList (Prelude.map apply revcomb))

interp :: String -> (Int -> Int)
interp c
    | length c == 3 = appendA (read [(c !! 1)])
    | elem '*' c = multiplyA (read [(c !! 2)])
    | elem '/' c = divideA (read [(c !! 2)])
    | elem '-' c = convertAtoB (read [(c !! 1)]) (read [(c !! 4)])
    | c == "[oct]" = oct
    | c == "[bksp]" = bksp

apply :: [String] -> Int
apply [] = 0
apply (x:xs) = (interp x) (apply xs)

appendA :: Int -> Int -> Int
appendA a 0 = a
appendA a base = read ((show base) ++ (show a))

multiplyA :: Int -> Int -> Int
multiplyA a base = a * base

divideA :: Int -> Int -> Int
divideA a base = base `div` a

convertAtoB :: Int -> Int -> Int -> Int
convertAtoB a b base = read $ Prelude.map (\x -> if x == head (show a) then head (show b) else x) (show base)

octPow :: Int -> Int -> Int
octPow base acc = if (8 ^ (acc+1)) > base then acc else octPow base (acc+1)

octRec :: Int -> Int -> String
octRec base 0 = show base
octRec base p = let
        rem = base `mod` (8 ^ p)
        quot = base `div` (8 ^ p)
    in
        (show quot) ++ (octRec rem (p-1))

oct :: Int -> Int
oct base = let
        p = octPow base 0
    in
        read (octRec base p)

bksp :: Int -> Int
bksp base = if base < 10 then 0 else read $ reverse $ tail $ reverse $ show base

mySplit :: (Char -> Bool) -> String -> [String]
mySplit p s =  case dropWhile p s of
        "" -> []
        s1 -> w : mySplit p s2
             where (w, s2) = break p s1
