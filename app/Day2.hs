module Day2 where

import Data.List (sortOn)

getInput :: Bool -> Int -> IO String
getInput True _ = readFile "inputs/day-2-example.txt"
getInput False _ = readFile "inputs/day-2.txt"

order :: (Num a) => Char -> a
order 'r' = 0
order 'o' = 1
order 'y' = 2
order 'g' = 3
order 'b' = 4
order 'v' = 5
order x = error ("Should not happen " ++ show x)

run :: Bool -> IO ()
run example = part1 example >> part2 example

part1 :: Bool -> IO ()
part1 example = do
  content <- getInput example 1
  let result = foldl moveRobot (0, 0) (filter (/= '\n') content)
  putStrLn ("Part 1: " ++ show (snd result))

moveRobot :: (Int, Int) -> Char -> (Int, Int)
moveRobot robot next
  | steps <= 0 = (nextIndex, snd robot + (steps + 6))
  | otherwise = (nextIndex, snd robot + steps)
  where
    nextIndex = order next
    steps = nextIndex - fst robot

order2 :: Char -> Int
order2 'r' = 0
order2 'o' = 5
order2 'y' = 4
order2 'g' = 3
order2 'b' = 2
order2 'v' = 1
order2 x = error ("Should not happen " ++ show x)

part2 :: Bool -> IO ()
part2 example = do
  content <- getInput example 2
  let result = foldl moveRobot (0, 0) (sortOn order2 (filter (/= '\n') content))
  putStrLn ("Part 2: " ++ show (snd result))
