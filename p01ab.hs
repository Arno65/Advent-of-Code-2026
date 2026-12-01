-- Advent of Code 2026 - Day 1 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/1
-- (Ter leering ende vermaeck...)
--
-- The product of the three most  appearing IDs is: 129518750
-- The product of the three least appearing IDs is: 284756420
--
-- (cl) by Arno Jacobs, 2026-12-01

module AoC2026d01ab where

import Data.List

data Part = One | Two  deriving Eq

-- Some initials
filename :: String
filename = "data/inputDay01_2026.txt"

-- Collect locations per height 
orderedTally :: (Ord a) => [a] -> [(Int,a)]
orderedTally = sort . map (\xs -> (length xs, head xs)) . group . sort

threeIDProduct :: [(Int,String)] -> Int
threeIDProduct = product . map (read . snd) . take 3

workPart :: Part -> [String] -> Int
workPart One = threeIDProduct . reverse . orderedTally
workPart Two = threeIDProduct .           orderedTally

main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 1  (Haskell)"
            day1 <- lines <$> readFile filename
            putStr "The product of the three most  appearing IDs is: "
            print $ workPart One day1
            putStr "The product of the three least appearing IDs is: "
            print $ workPart Two day1            
            putStrLn "0K.\n"
        
-- End of code
