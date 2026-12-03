-- Advent of Code 2026 - Day 3 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/3
-- (Ter leering ende vermaeck...)
--
-- The number of squares for part one is: 285
-- The number of squares for part two is: 912
--
-- (cl) by Arno Jacobs, 2026-12-03

module AoC2026d03ab where

-- Some initials
filename :: String
filename = "data/inputDay03_2026.txt"

type Position       = (Int,Int)
type TreePositions  = [Position]

treeChar :: Char
treeChar = '#'

-- Parse grid and create a list op Tree positions
getAllTreePositions :: [String] -> TreePositions
getAllTreePositions forest =    [   (x,y) 
                                |   (trees,y) <- zip forest [0..], 
                                    (tree, x) <- zip trees  [0..], 
                                    tree == treeChar ]

-- Count all the squares formed by the trees
-- Part one is for the grid-aligned squares,    set 'rotation' False
-- Part two is also for rotated squares,        set 'rotation' True
--
countSquares :: TreePositions -> Bool -> Int
countSquares []                                    _         = 0
countSquares (treePosition:remainingTreePositions) rotation  = 
        countSquares' treePosition remainingTreePositions rotation
    +   countSquares               remainingTreePositions rotation
        where
            countSquares' (tpx,tpy) remainingTreePositions rotation =
                sum [ 1 |   (px,py) <- remainingTreePositions, 
                            rotation || py == tpy, 
                            hasSquare (tpx,tpy) (px,py) remainingTreePositions ]
            --
            hasSquare (x1,y1) (x2,y2) xys = elem (x3,y3) xys && elem (x4,y4) xys
                where
                    -- Create remaining points for a square
                    (dx,dy) = (x2-x1,y2-y1)
                    (x3,y3) = (x2-dy,y2+dx)
                    (x4,y4) = (x3-dx,y3-dy)

main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 3  (Haskell)"
            forest <- getAllTreePositions <$> lines <$> readFile filename
            putStr "The number of squares for part one is: "
            print $ countSquares forest False
            putStr "The number of squares for part two is: "
            print $ countSquares forest True
            putStrLn "0K.\n"
        

-- End of code
