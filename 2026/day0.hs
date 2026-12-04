import System.IO
import Debug.Trace

getInput :: FilePath -> IO Bool
getInput fp = do
        rf <- readFile fp
        let lns = lines rf
        return True 

mySplit :: (Char -> Bool) -> String -> [String]
mySplit p s =  case dropWhile p s of
        "" -> []
        s1 -> w : mySplit p s2
             where (w, s2) = break p s1
