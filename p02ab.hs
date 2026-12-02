-- Advent of Code 2026 - Day 2 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/2
-- (Ter leering ende vermaeck...)
--
-- The travel distance for part one is: 3840
-- The travel distance for part two is: 6493
--
-- (cl) by Arno Jacobs, 2026-12-02

module AoC2026d02ab where

-- Some initials
filename :: String
filename = "data/inputDay02_2026.txt"

wayPointsPattern :: String
wayPointsPattern = concat $ repeat "roygbv"

-- Walk the walk...
runRobotProgram1 :: String -> String -> Int
runRobotProgram1 _            []            = 0
runRobotProgram1 (_:cPattern) (p:rProgram)  = distance + runRobotProgram1 remainingPattern rProgram
    where
        distance            = 1 + length (takeWhile (/=p) cPattern)
        remainingPattern    = dropWhile (/=p) cPattern 

runRobotProgram2a :: String -> String -> Int
runRobotProgram2a (r:cPattern) program = runRobotProgram1 (r:cPattern) rearrangedProgram
    where
        helperChar          = head cPattern
        sortPattern         = reverse ([helperChar] ++ takeWhile (/=helperChar) (tail cPattern))
        rearrangedProgram   = orderBy sortPattern program
    --  orderBy :: String -> String -> String
        orderBy []      _       = []
        orderBy (s:rsp) program = filter (==s) program ++ orderBy rsp (filter (/=s) program)

-- The Quick verion based on logic & counting, not on walking the walk
runRobotProgram2b :: String -> String -> Int
runRobotProgram2b (r:cPattern) program = distance
    where
        numberOfInstructions    = 1 + length (takeWhile (/=r) cPattern)
        programLength           = length program
        -- because ALL instuctions "roygbv" are in the program, 
        -- the first (red) instruction will only 6 steps for every 'red' in the program
        -- the rest of all (colours) instructions will do a first step of 5 and the rest are all 6 steps
        distance                = (programLength - (numberOfInstructions - 1)) * numberOfInstructions
                                + (numberOfInstructions - 1) * (numberOfInstructions - 1)


main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 2  (Haskell)"
            day2 <- readFile filename
            putStr "The travel distance for part one is: "
            print $ runRobotProgram1 wayPointsPattern day2
            putStr "The travel distance for part two is: "
            print $ runRobotProgram2b wayPointsPattern day2


            putStrLn "0K.\n"

            print $ length day2
        
-- End of code
