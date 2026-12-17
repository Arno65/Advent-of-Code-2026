-- Advent of Code 2026 - Day 6 part One and Two
-- Solutions in Haskell
-- https://adventofcode.com/2026/day/6
-- (Ter leering ende vermaeck...)
--
-- The ID of the light exactly in the middle of the grid is:  1298
-- The coordinates of the light with ID 2026 are:             (44,57)
--
-- (cl) by Arno Jacobs, 2026-12-17

{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-} 

module AoC2026d06ab where

import Data.List.Split  (splitOn) 
import Data.List        (transpose)

type Instruction    = (Int,[Int])
type Instructions   = [Instruction]
-- ((ID,links) , number of Manhattan style steps from corner)
type Steps          = (Instruction,Int)     
type StepsList      = [Steps]
-- For part two
type IDPair         = (Int,Int)
type IDPairs        = [IDPair]
type Location       = (Int,Int)
type IDLocation     = (Int,Location)
type IDLocations    = [IDLocation]
type Grid           = [[Int]]
type Grids          = [Grid]

-- Some initials
filename :: String
filename = "data/inputDay06_2026.txt"

knownCoordinates :: IDLocations
knownCoordinates = [(1,(47,30)),(2,(29,59)),(3,(56,35))]


-- quick sort but only store unique elements
-- So: [2,4,3,1,1,2,3,5,2,6,3,4] -> [1,2,3,4,5,6]
usort :: Ord a => [a] -> [a]
usort []     = []
usort (e:rl) = usort smaller ++ [e] ++ usort bigger
                where
                    smaller = filter (<e) rl
                    bigger  = filter (>e) rl 

-- ----------- ----------- ----------- ----------- ----------- ----------- ----------- ---------
-- Parse data
--
parseInstructions :: [String] -> Instructions
parseInstructions xss = getAllInstructions firstParse allIDs 
    where
        allIDs      = getAllIDs xss
        firstParse  = workFirstParse xss
    --  getAllIDs :: [String] -> [Int]
        getAllIDs = usort . concat . map getAllIDs'
            where
                getAllIDs' xs = [read id0s] ++ map read (splitOn "," idss)
                    where
                        (id0s:idss:_) = splitOn "-" xs
    --  workFirstParse :: [String] -> Instructions        
        workFirstParse = map pairIDs
            where
                pairIDs xs = (read id0s, map read (splitOn "," idss))
                    where
                        (id0s:idss:_) = splitOn "-" xs

getAllInstructions :: Instructions -> [Int] -> Instructions
getAllInstructions xs ids = map (getAllInstructions' xs) ids
    where
    --  getAllInstructions' :: Instructions -> Int -> Instruction
        getAllInstructions' xs id0 
            | link1 /= [] && link2 /= []    = (id0,lp12)
            | link1 /= [] && link2 == []    = (id0,lp1)
            | otherwise                     = (id0,link2)
                where
                    link1 = filter (\(idx,_) -> idx == id0) xs
                    lp1   = usort $ snd $ head link1
                    link2 = [ i | (i,ls) <- xs, elem id0 ls ]
                    lp12  = usort $ lp1 ++ link2

-- ----------- ----------- ----------- ----------- ----------- ----------- ----------- ---------
-- Part one
--
findMiddleID :: Grid -> Int
findMiddleID grid = grid !! (my `div` 2) !! (mx `div` 2)
    where
        mx = length $ head grid 
        my = length grid

-- First step, a corner and a direction
makeGrid :: Instructions -> Grid
makeGrid instructions = toXYGrid $ makeGrid' nextInstructions (topLeftCorner,(0,0)) rightSide downSide
    where
        -- Just pick a corner and a left side
        (topLeftCorner,(rightSide:downSide:_))  = head $ filter (\(_,ls) -> length ls == 2) instructions
        nextInstructions                        = removeLinkedID instructions (topLeftCorner,rightSide)
        -- Now row by row
        makeGrid' instructions currentIDLocation rightID nextRowID = makeGridRemainingRows nextInstructions newRow 0 -- nextRowID
                where
                    (nextInstructions,newRow) = makeGridRow1 instructions [currentIDLocation] rightID
    --  toXYGrid :: IDLocations -> Grid
        toXYGrid idLocations = [[ getIDfromLocation (x,y) idLocations | x <- [0..maxX]] | y <- [0..maxY] ] 
            where
                maxHelper   = map snd idLocations
                maxX        = maximum $ map fst maxHelper 
                maxY        = maximum $ map snd maxHelper
    --  getIDfromLocation :: Location -> IDLocations -> Int
        getIDfromLocation findXY = fst . head . filter (\(_,lXY) -> lXY == findXY) 

makeGridRow1 :: Instructions -> IDLocations -> Int -> (Instructions,IDLocations)
makeGridRow1 instructions clss rightID
    | il == [] || ict == [] = error $ "  * * * Instruction NOT found! * * *  " ++ show instructions
    | cornerTest < 2        = (nextInstructions,nextLss)
    | otherwise             = makeGridRow1 nextInstructions nextLss nextID
        where
            ((cID,(cX,cY)):_)   = clss
            rightIDlocation     = (rightID,(cX+1,cY))
            il                  = getInstruction rightID instructions
            (lID,lls)           = head il
            nextID              = nextIDRowRight lls instructions (map fst clss)
            --
            nextInstructions    = removeLinkedID instructions (cID,rightID)
            nextLss             = (rightIDlocation:clss)
            ict                 = getInstruction rightID nextInstructions -- helper for corner / border test
            cornerTest          = (length . snd . head) ict

removeLinkedID :: Instructions -> IDPair -> Instructions
removeLinkedID instructions (si,li)   
    | selected1    == [] || selected2    == []  = instructions      -- not sure but this seems to work 0K. 
    | removedLink1 == [] && removedLink2 == []  =                                           remainingInstructions
    | removedLink1 == []                        = [(li,removedLink2)]                   ++  remainingInstructions
    | removedLink2 == []                        = [(si,removedLink1)]                   ++  remainingInstructions
    | otherwise                                 = [(si,removedLink1),(li,removedLink2)] ++  remainingInstructions
        where
            selected1                   = filter (\(i,_) -> i == si) instructions
            selected2                   = filter (\(i,_) -> i == li) instructions
            selectedInstructionLink1    = snd $ head selected1
            removedLink1                = filter (/= li) selectedInstructionLink1
            selectedInstructionLink2    = snd $ head selected2
            removedLink2                = filter (/= si) selectedInstructionLink2
            remainingInstructions       = filter (\(i,_) -> i /= si && i /= li) instructions

makeGridRemainingRows :: Instructions -> IDLocations -> Int -> IDLocations
makeGridRemainingRows instructions clss workedColumn
    | linkedLocations == [] = clss
    | otherwise             = clss ++ makeGridRemainingRows nextInstructions nextLocations (workedColumn + 1)
        where
            haveLocation        = map fst $ filter (\(_,(_,y)) -> y <= workedColumn) clss
            linkedLocations     = [ (i,(head lis,(lX,lY+1))) | 
                                        (i,(lX,lY)) <- clss, 
                                        let lis = getLinkedIDs i haveLocation instructions,
                                        lis /= [] ]
            nextLocations       = map snd linkedLocations
            nextInstructions    = removeLinkedIDs instructions $ map (\(l1,(l2,_)) -> (l1,l2)) linkedLocations
        --  removeLinkedIDs :: Instructions -> IDPairs -> Instructions
            removeLinkedIDs instructions []             = instructions
            removeLinkedIDs instructions (lp12:rls)  = removeLinkedIDs (removeLinkedID instructions lp12) rls

getLinkedIDs :: Int -> [Int] -> Instructions -> [Int]
getLinkedIDs i haveLocation instructions = [ l | l <- ls, not (elem l haveLocation) ]
    where
        ls = map fst $ filter (\(_,ls) -> elem i ls) instructions
 
nextIDRowRight :: [Int] -> Instructions -> [Int] -> Int
nextIDRowRight lls instructions worked
    | nextIDs == [] = error $ "  * * * Next ID NOT found! * * *  " ++ show worked
    | otherwise     = (snd . head . usort) nextIDs
        where
            nextIDs = [ (length nls,l) | 
                            l <- lls, 
                            not (elem l worked), 
                            let (_,nls) = head (getInstruction l instructions) ]

getInstruction :: Int -> Instructions -> Instructions
getInstruction cID = filter (\(i,_) -> i == cID)  

getLocationFromGrid :: Int -> Grid -> Location
getLocationFromGrid _   []      = error "  * * * No grid data available * * *  "
getLocationFromGrid gID grid
    | locations == []   = error "  * * * No location found! * * *  "
    | otherwise         = head locations
        where
            maxX = length (head grid)
            maxY = length grid
            locations = [ (x,y) |   x <- [0..maxX - 1],
                                    y <- [0..maxY - 1],
                                    gID == grid !! y !! x  ]

-- ----------- ----------- ----------- ----------- ----------- ----------- ----------- ---------
-- Part two
--
spot2026 :: Grid -> Location
spot2026 grid = sumPairs locationID2026 delta1   -- (44,57)
    where
        allGrids        = allRotationsAndTranspose grid
        matchingGrid    = findMatch allGrids knownCoordinates
        referenceID1    = snd $ head knownCoordinates
        locationID1     = getLocationFromGrid 1    matchingGrid
        locationID2026  = getLocationFromGrid 2026 matchingGrid
        delta1          = deltaPairs referenceID1 locationID1
        --
        -- The light with ID 1 goes at coordinates 47,30.
        -- The light with ID 2 goes at coordinates 29,59.
        -- The light with ID 3 goes at coordinates 56,35.
        
allRotationsAndTranspose :: Grid -> Grids
allRotationsAndTranspose grid0 = [ grid0, grid90, grid180, grid270, gridt0, gridt90, gridt180, gridt270 ]
    where
        grid90  = rotate_90_cw grid0
        grid180 = rotate_90_cw grid90
        grid270 = rotate_90_cw grid180
        --
        gridt0      = transpose grid0
        gridt90     = rotate_90_cw gridt0
        gridt180    = rotate_90_cw gridt90
        gridt270    = rotate_90_cw gridt180
    --  rotate_90_cw :: [[a]] -> [[a]]
        rotate_90_cw matrix = [[ matrix !! (ny-y-1) !! x | y <- [0..ny-1]] | x <- [0..nx-1]]
            where
                ny = length matrix
                nx = length $ head matrix

findMatch :: Grids -> IDLocations -> Grid
findMatch []            _                = error "  * * * Grid NOT found! * * *   "
findMatch (grid:rgrids) knownCoordinates
    | dXY1 == dXY2 && dXY1 == dXY3  = grid
    | otherwise                     = findMatch rgrids knownCoordinates
        where
            ((_,kXY1):(_,kXY2):(_,kXY3):_) = knownCoordinates
            gXY1    = getLocationFromGrid 1 grid
            gXY2    = getLocationFromGrid 2 grid
            gXY3    = getLocationFromGrid 3 grid
            dXY1    = deltaPairs kXY1 gXY1
            dXY2    = deltaPairs kXY2 gXY2
            dXY3    = deltaPairs kXY3 gXY3

deltaPairs :: Location -> Location -> Location
deltaPairs (x1,y1) (x2,y2) = (x1-x2,y1-y2)

sumPairs :: Location -> Location -> Location
sumPairs (x1,y1) (x2,y2) = (x1+x2,y1+y2)

-- ----------- ----------- ----------- ----------- ----------- ----------- ----------- ---------
-- Helper code for pretty printing 
--
prettyGrid :: Grid -> IO ()
prettyGrid = printSList . map (concat . map prettyGridID)
    where
        prettyGridID i = drop (length si - 5) si 
            where 
                si = "     " ++ show i

-- Print list -> one element each line
printList :: Show a => [a] -> IO ()
printList []     = return ()
printList (l:ls) = do  print l
                       printList ls

printSList :: [String] -> IO ()
printSList []     = return ()
printSList (l:ls) = do  putStrLn l
                        printSList ls


main :: IO ()
main = do   putStrLn "Advent of Code 2026 - day 6  (Haskell)"
            grid <- makeGrid <$> parseInstructions <$> lines <$> readFile filename            
            putStr "The ID of the light exactly in the middle of the grid is:  "
            print $ findMiddleID grid  
            putStr "The coordinates of the light with ID 2026 are:             "
            print $ spot2026 grid
            putStrLn "0K.\n"

-- End of code

