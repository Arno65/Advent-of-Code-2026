-- Advent of Code 2026 - Day 5 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/5
-- (Ter leering ende vermaeck...)
--
-- The sum of every number reachable in at most three button presses is:  21665
-- The sum of every number reachable in any button presses is:            40020712
--
-- (cl) by Arno Jacobs, 2026-12-08

{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-} 

-- module AoC2026d05ab where

import Data.List.Split  (splitOn) 
import Numeric          (showOct)

-- Some initials
filename :: String
filename = "data/inputDay05_2026.txt"
-- [1->9] [5] [/3] [0->1] [oct] [9] [*7] [bksp] [*9]

maxValue :: Int
maxValue = 10000

testButtons :: String
testButtons = "[9] [*9] [/2] [1->9] [oct] [bksp]"

data Button =       Digit       Int
                |   Multiply    Int
                |   Divide      Int
                |   Replace     Int Int
                |   Oct 
                |   Bksp 
                        deriving (Eq,Show)

type Buttons = [Button]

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

applyButtons :: Buttons -> Int
applyButtons = applyButtons' 0
    where
        applyButtons' cr []                  = cr
        applyButtons' cr (button:rButtons)   = applyButtons' nr rButtons
            where
                nr = applyButton cr button

applyButtonsMax :: Int -> Buttons -> Int
applyButtonsMax mx = applyButtonsMax' 0 mx
    where
        applyButtonsMax' cr mx []                  = cr
        applyButtonsMax' cr mx (button:rButtons)   
            | nr > mx   = cr
            | otherwise = applyButtonsMax' nr mx rButtons
                where
                    nr = applyButton cr button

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

sumMax3ButtonPresses :: Buttons -> Int
sumMax3ButtonPresses buttons = (sum . usort) values
    where
        values  = [ applyButtons [b1,b2,b3] | 
                        b1 <- filter makeDigitButton buttons, 
                        b2 <- buttons, 
                        b3 <- buttons ]

sumAnyButtonPresses :: Buttons -> Int
sumAnyButtonPresses buttons = sum $ iterateSumAnyButtonPresses firstValues buttons
    where
        firstValues = usort [ applyButtonsMax maxValue [b1,b2,b3,b4] | 
                                b1 <- filter makeDigitButton buttons, 
                                b2 <- buttons,  b3 <- buttons,
                                b4 <- buttons,  b5 <- buttons ]

iterateSumAnyButtonPresses :: [Int] -> Buttons -> [Int]
iterateSumAnyButtonPresses values buttons
    | newValues == values   = values
    | otherwise             = iterateSumAnyButtonPresses newValues buttons 
        where
            newValues = usort $ values ++ [ nv | 
                                            button  <- buttons, 
                                            value   <- values,
                                            let nv = applyButton value button,
                                            nv < maxValue ]

main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 5  (Haskell)"
            buttons <- parseButtonString <$> readFile filename            
            putStr "The sum of every number reachable in at most three button presses is:  "
            print $ sumMax3ButtonPresses buttons
            putStr "The sum of every number reachable in any button presses is:            "
            print $ sumAnyButtonPresses buttons
            putStrLn "0K.\n"
        
-- End of code

