-- Advent of Code 2026 - Day 5 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/5
-- (Ter leering ende vermaeck...)
--
-- The sum of every number reachable in at most three button presses is:  21665
-- The sum of every number reachable in any button presses is:            40020712
--
-- (cl) by Arno Jacobs, 2026-12-16  (v.2)

{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-} 

-- module AoC2026d05ab where

import Data.List.Split  (splitOn) 
import Numeric          (showOct)

data Button =       Digit       Int
                |   Multiply    Int
                |   Divide      Int
                |   Replace     Int Int
                |   Oct 
                |   Bksp 
                        deriving (Eq,Show)

type Buttons = [Button]

-- Some initials
filename :: String
filename = "data/inputDay05_2026.txt"

maxValue :: Int
maxValue = 10000

endless :: Int
endless = 99999 -- just NOT 3

-- quick sort but only store unique elements
-- So: [2,4,3,1,1,2,3,5,2,6,3,4] -> [1,2,3,4,5,6]
usort :: Ord a => [a] -> [a]
usort []     = []
usort (e:rl) = usort smaller ++ [e] ++ usort bigger
                where
                    smaller = filter (<e) rl
                    bigger  = filter (>e) rl 

parseButtonString :: String -> Buttons
parseButtonString bs = map stringToButton (splitOn " " bs)
    where
        stringToButton (_:sButton)
            | tButton == "bksp"     = Bksp
            | tButton == "oct"      = Oct
            | hButton == '/'        = Divide    d
            | hButton == '*'        = Multiply  d
            | length tButton > 2    = Replace   d1 d2
            | otherwise             = Digit     d1
                where 
                    tButton = init sButton
                    hButton = head tButton            
                    d       = read $ tail tButton
                    d1      = read [head tButton]
                    d2      = read [last tButton]

makeDigitButton :: Button -> Bool
makeDigitButton (Digit _)       = True
makeDigitButton (Replace 0 _)   = True
makeDigitButton _               = False

applyButton :: Int -> Button -> Int
applyButton cr (Digit d)         = 10 * cr + d
applyButton cr (Multiply d)      = cr * d
applyButton cr (Divide d)        = cr `div` d
applyButton cr Oct               = read $ showOct cr ""
applyButton cr Bksp              = cr `div` 10
applyButton cr (Replace d1 d2)   = 
    read [ if c == d1c then d2c else c | c <- show cr ]
        where
            d1c = head $ show d1 
            d2c = head $ show d2 

applyButtons :: Int -> Buttons -> Int
applyButtons mx = applyButtons' 0 mx
    where
        applyButtons' cr mx []                  = cr
        applyButtons' cr mx (button:rButtons)   
            | nr > mx   = cr
            | otherwise = applyButtons' nr mx rButtons
                where
                    nr = applyButton cr button

sumButtonsPresses :: Int -> Buttons -> Int
sumButtonsPresses pressCount buttons = sum $ iterateSumAnyButtonPresses pressCount firstValues buttons
    where
        firstValues = usort [ applyButtons maxValue (take pressCount [b1,b2,b3,b4]) | 
                                b1 <- filter makeDigitButton buttons,
                                b2 <- buttons,  b3 <- buttons, b4 <- buttons ]

iterateSumAnyButtonPresses :: Int -> [Int] -> Buttons -> [Int]
iterateSumAnyButtonPresses pressCount values buttons
    | pressCount == 3       = values
    | newValues  == values  = values
    | otherwise             = iterateSumAnyButtonPresses pressCount newValues buttons 
        where
            newValues = usort $ values ++ [ nv |    button  <- buttons, 
                                                    value   <- values,
                                                    let nv = applyButton value button,
                                                    nv < maxValue ]

main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 5  (Haskell)"
            buttons <- parseButtonString <$> readFile filename            
            putStr "The sum of every number reachable in at most three button presses is:  "
            print $ sumButtonsPresses 3 buttons
            putStr "The sum of every number reachable in any button presses is:            "
            print $ sumButtonsPresses endless buttons
            putStrLn "0K.\n"
        
-- End of code

