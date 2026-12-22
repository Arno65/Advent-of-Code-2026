-- Advent of Code 2026 - Day 7 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/7
-- (Ter leering ende vermaeck...)
--
--  The coordinates of the SHOVEL are: (19811,18879)
--  The coordinates of the X      are: (16335,17193)
--
-- (cl) by Arno Jacobs, 2026-12-22


{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-} 

module AoC2026d07ab where

import Data.List.Split (splitOn) 
import System.Process

-- Some initials
filename :: String
filename = "data/inputDay07_2026.txt"

type Location       = (Int,Int)
type Position       = (String,Location)
type Positions      = [Position]
type Instructions   = [Instruction]

data Instruction    =       At              Position
                        |   Between         (String, (String,String))
                        |   RelativeFrom    (String,Position)
                        |   Unknown  
                            deriving (Eq,Show)

-- A String like "-10" to Int -10
readString :: String -> Int
readString ('-':xs) = - readString xs
readString ('+':xs) = readString xs
readString xs       = read xs

-- A String like "-10,23" to Location (-10,23)
readLocation :: String -> Location
readLocation xs = (readString sc1, readString sc2) 
    where 
        (sc1:sc2:[]) = splitOn "," xs

parseInstruction :: [String] -> Instruction
parseInstruction (x:xs) 
    | xs!!1 == "at"         = At (x,readLocation (xs!!2))
    | xs!!1 == "between"    = Between (x,(xs!!2,xs!!4))
    | xs!!2 == "from"       = RelativeFrom (x,(xs!!3,readLocation (xs!!1)))
    | otherwise             = Unknown
    
parseInstructions :: [String] -> Instructions
parseInstructions = map (parseInstruction . splitOn " ")

-- quick sort but only store unique elements
-- So: [2,4,3,1,1,2,3,5,2,6,3,4] -> [1,2,3,4,5,6]
usort :: Ord a => [a] -> [a]
usort []     = []
usort (e:rl) = usort smaller ++ [e] ++ usort bigger
                where
                    smaller = filter (<e) rl
                    bigger  = filter (>e) rl

---------------------------------------------------------------------------------------------------------
-- Z3 SMT code
--
generateZ3SMT :: Instructions -> String
generateZ3SMT instructions = unlines $  [   "(set-logic LIA)",
                                            "(set-option :produce-models true)" ]
                                    ++      variables2SMT       instructions  
                                    ++      instructions2SMT    instructions
                                    ++  [   "(check-sat)",
                                            "(get-model)",
                                            "(exit)" ]

variables2SMT :: Instructions -> [String]
variables2SMT = concat . map addSMTandXY . usort . concat . map getNames
    where
        addSMTandXY name =    [ "(declare-const " ++ name ++ "x Real)",
                                "(declare-const " ++ name ++ "y Real)" ]
    --  getNames :: Instruction -> [String]
        getNames (At (name,_))              = [name]
        getNames (Between (n1,(n2,n3)))     = [n1,n2,n3]
        getNames (RelativeFrom (n1,(n2,_))) = [n1,n2]
        getNames _                          = []

instructions2SMT :: Instructions -> [String]
instructions2SMT = concat . map getAssert

getAssert :: Instruction -> [String]
getAssert (At (name,(x,y)))                 = [ "(assert (= " ++ name ++ "x " ++ show x ++ "))",
                                                "(assert (= " ++ name ++ "y " ++ show y ++ "))" ]
getAssert (Between (n1,(n2,n3)))            = [ "(assert (= (* 2 " ++ n1 ++ "x) (+ " ++ n2 ++ "x " ++ n3 ++ "x)))",
                                                "(assert (= (* 2 " ++ n1 ++ "y) (+ " ++ n2 ++ "y " ++ n3 ++ "y)))" ]
getAssert (RelativeFrom (n1,(n2,(dx,dy))))  = [ "(assert (= " ++ n1 ++ "x (+ " ++ n2 ++ "x " ++ show dx ++ ")))",
                                                "(assert (= " ++ n1 ++ "y (+ " ++ n2 ++ "y " ++ show dy ++ ")))" ] 
getAssert _                         = []


-- Extract the data from the z3 output
getCoordinates :: String -> [String] -> String
getCoordinates name z3results = "(" ++ x ++ "," ++ y ++ ")"
    where
        x = getXYCoordinate (name ++ "x") z3results
        y = getXYCoordinate (name ++ "y") z3results

getXYCoordinate :: String -> [String] -> String
getXYCoordinate _    []     = ""
getXYCoordinate name (x:xs) | name == testName  = rv
                            | otherwise         = getXYCoordinate name xs
    where
        testName    = take (length name) $ drop 14 x
        rv          = takeWhile (\c -> c /= '.') $ drop 4 $ head xs -- Values are 'Real'


main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 7  (Haskell)"
            z3SMT       <- generateZ3SMT <$> parseInstructions <$> lines <$> readFile filename       
            -- Let 'z3' do all the work     
            z3output    <- lines <$> readCreateProcess (proc "z3" ["-in"]) { std_in = CreatePipe } z3SMT
            putStrLn $ "The coordinates of the SHOVEL are: " ++ getCoordinates "SHOVEL" z3output
            putStrLn $ "The coordinates of the X      are: " ++ getCoordinates "X"      z3output
            putStrLn "0K.\n"
            
-- End of code

