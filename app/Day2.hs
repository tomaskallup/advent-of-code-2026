module Day2 where

import Data.List (sortOn)

getInput :: Bool -> Int -> IO String
getInput True _ = readFile "inputs/day-2-example.txt"
getInput False _ = readFile "inputs/day-2.txt"

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Show, Eq, Enum, Bounded)

waypointCount :: Int
waypointCount = length [minBound .. maxBound :: Waypoint]

parseWaypoint :: Char -> Waypoint
parseWaypoint 'r' = Red
parseWaypoint 'o' = Orange
parseWaypoint 'y' = Yellow
parseWaypoint 'g' = Green
parseWaypoint 'b' = Blue
parseWaypoint 'v' = Violet
parseWaypoint x = error ("Should not happen, unknow Waypoint " ++ show x)

order :: Waypoint -> Int
order = fromEnum

orderFromRed :: Waypoint -> Int
orderFromRed w = negate (fromEnum w) `mod` 6

run :: Bool -> IO ()
run example = part1 example >> part2 example

part1 :: Bool -> IO ()
part1 example = do
  content <- getInput example 1
  let waypoints = map parseWaypoint (filter (/= '\n') content)
  let result = foldl moveRobot (0, 0) waypoints
  putStrLn ("Part 1: " ++ show (snd result))

moveRobot :: (Int, Int) -> Waypoint -> (Int, Int)
moveRobot robot next
  | steps <= 0 = (nextIndex, snd robot + (steps + 6))
  | otherwise = (nextIndex, snd robot + steps)
  where
    nextIndex = order next
    steps = nextIndex - fst robot

part2 :: Bool -> IO ()
part2 example = do
  content <- getInput example 2
  let waypoints = map parseWaypoint (filter (/= '\n') content)
  let result = foldl moveRobot (0, 0) (sortOn orderFromRed waypoints)
  putStrLn ("Part 2: " ++ show (snd result))
