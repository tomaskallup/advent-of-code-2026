module Day1 where

import Data.List

getInput :: Bool -> Int -> IO String
getInput True _ = readFile "inputs/day-1-example.txt"
getInput False _ = readFile "inputs/day-1.txt"

run :: Bool -> IO ()
run example = part1 example >> part2 example

part1 :: Bool -> IO ()
part1 example = do
  content <- getInput example 1
  let result = solve (lines content) False
  putStrLn ("Part 1: " ++ show result)

solve :: [String] -> Bool -> Int
solve list asc
  | asc = productOfTop3 counts
  | otherwise = productOfTop3 (reverse counts)
  where
    counts = sortOn length (group (sort list))

productOfTop3 :: [[String]] -> Int
productOfTop3 = product . map (read . head) . take 3

part2 :: Bool -> IO ()
part2 example = do
  content <- getInput example 2
  let result = solve (lines content) True
  print (sort (group (sort (lines content))))
  putStrLn ("Part 2: " ++ show result)
