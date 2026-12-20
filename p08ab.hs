-- Advent of Code 2026 - Day 8 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/8
-- (Ter leering ende vermaeck...)
--
-- The password is for part one: fhdfgshdrwgshqhd
-- The password is for part two: frwhsgfdqfrwgsdh
--
--
-- (cl) by Arno Jacobs, 2026-12-08

{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-} 

-- module AoC2026d08ab where

import qualified Data.Sequence as Seq 
import Data.Foldable (toList)

-- Some initials
seed :: String
seed = "rqfdhsgw"

passwordStartPartOne :: Int
passwordStartPartOne = 1298

passwordStartPartTwo :: Int
passwordStartPartTwo = 10^14 + 1298

passwordLength :: Int
passwordLength = 16

isqrt :: Int -> Int
isqrt = floor . sqrt . fromIntegral

sigma :: Int -> Int
sigma n = n * (n+1) `div` 2

-- ABC formula with 'a' and 'b' equal 1
-- For naturals, with only the largest positive solution
calculateMinimalIterations :: Int -> Int
calculateMinimalIterations minusC
    | bigD < 0      = 0
    | otherwise     = minimizeIterations minusC n 
        where
            bigD    = 8 * minusC - 1
            n       = isqrt bigD `div` 2
        --  minimizeIterations :: Int -> Int -> Int
            minimizeIterations i n  
                | sigma n < i   = minimizeIterations i (n+1)
                | otherwise     = n

extendSeed :: String -> Int -> Int -> String
extendSeed initialSeed startStep = 
    toList . extend (Seq.fromList initialSeed) startStep
        where
            extend acc _    0     = acc
            extend acc step iters = extend (acc Seq.>< extension) (step + 1) (iters - 1)
                where
                    slice     = Seq.take step $ Seq.drop (step - 1) acc
                    extension = Seq.reverse slice

getPassword :: String -> Int -> Int -> String 
getPassword seed pws pwl = password 
    where 
        seedLength          = length seed
        ni                  = calculateMinimalIterations $  pws + pwl
        minimalSeedLength   = 2 * ni
        minimalIterations   = calculateMinimalIterations minimalSeedLength
        minimalExtendedSeed = extendSeed seed 1 minimalIterations
        seedPart            = reverse . take ni $ drop (ni-1) minimalExtendedSeed
        startOfPart         = sigma (ni - 1) + 1
        startPassword       = pws - startOfPart - seedLength
        password            = take pwl $ drop startPassword seedPart

main :: IO ()
main = do   putStrLn   "Advent of Code 2026 - day 8  (Haskell)"
            putStrLn $ "The password for part 1: " ++ getPassword seed passwordStartPartOne passwordLength
            putStrLn $ "The password for part 2: " ++ getPassword seed passwordStartPartTwo passwordLength
            putStrLn "0K.\n"
    
-- End of code
