import System.IO
import Debug.Trace

getInput :: FilePath -> IO Int
getInput fp = do
        rf <- readFile fp
        let lns = lines rf
        return $ sum (map (minLength 1) [concat lns]) 

minLength :: Int -> String -> Int
minLength c whole = if findMask whole c then c else minLength (c + 1) whole

findMask :: String -> Int -> Bool
findMask whole len = let
        len_w = length whole
        len_p = (len - (len_w `mod` len))
        str_p = whole ++ take len_p (repeat '?')
        lst = map (\x -> [ fst y | y <- zip str_p [0..(len_w + len_p)], (snd y) `mod` len == x, fst y /= '?' ]) [0..len-1]
    in
        foldr (&&) True (map allequal lst)

allequal :: String -> Bool
allequal [] = True
allequal [x] = True
allequal (x:xs) = (x == head xs) && (allequal xs)
