-- Advent of Code 2026 - Day 4 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/4
-- (Ter leering ende vermaeck...)
--
-- The total number of required instructions is:  8048
-- The fewest number of instructions required is: 1846
--
-- (cl) by Arno Jacobs, 2026-12-04

module AoC2026d04ab where

-- Some initials
filename :: String
filename = "data/inputDay04_2026.txt"

minimalInstructions :: String -> Int
minimalInstructions barcode
    | known == []   = 1
    | otherwise     = head [ p | p <- [1..length barcode], isValid p ]
         where
            known       = [ (ix,cc) | (ix,cc) <- zip [0..] barcode, cc /= '?']
            isValid p   = check known []
                where
                    check []          _     = True
                    check ((ix,cc):xs) seen  =
                        case lookup (mod ix p) seen of
                            Just c  -> c == cc && check xs seen
                            Nothing -> check xs ((mod ix p, cc) : seen)

countInstructions1 :: [String] -> Int
countInstructions1 = sum . map minimalInstructions

countInstructions2 :: [String] -> Int
countInstructions2 = minimalInstructions . concat

main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 4  (Haskell)"
            barcodes <- lines <$> readFile filename
            putStr "The total number of required instructions is:  "
            print $ countInstructions1 barcodes
            putStr "The fewest number of instructions required is: "
            print $ countInstructions2 barcodes
            putStrLn "0K.\n"
        
-- End of code
