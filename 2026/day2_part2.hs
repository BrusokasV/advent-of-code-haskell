import System.IO
import Debug.Trace
import Data.List

getInput :: FilePath -> IO Int
getInput fp = do
        rf <- readFile fp
        let lns = lines rf
        return $ runInstruction (lns !! 0) (drop 1 $ cycle "roygbv")

moveRobot :: Char -> String -> Int
moveRobot c [] = 0
moveRobot c (x:xs) = if x == c then 1 else 1 + (moveRobot c xs)

runInstruction :: String -> String -> Int
runInstruction _ [] = 0
runInstruction [] _ = 0
runInstruction instr path = let
        d_l = reverse $ sortOn snd $ [ (x, (moveRobot x path)) | x <- instr ]
        d = snd (head d_l)
        r_instr = map fst (tail d_l)
        r_path = drop d path
    in
        d + (runInstruction r_instr r_path)
