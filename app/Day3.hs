module Day3 where

import Data.List (tails, (!?))
import Data.Maybe

getInput :: Bool -> Int -> IO String
getInput True 2 = readFile "inputs/day-3-example-2.txt"
getInput True _ = readFile "inputs/day-3-example.txt"
getInput False _ = readFile "inputs/day-3.txt"

run :: Bool -> IO ()
run example = part1 example >> part2 example

enumerate :: [a] -> [(Int, a)]
enumerate = zip [0 ..]

combinations :: [a] -> [(a, [a])]
combinations xs =
  [(x, ys) | x : ys <- tails xs, not (null ys)]

getCorners :: String -> [Int]
getCorners input = map fst (filter ((== '#') . snd) zipped)
  where
    zipped = enumerate input

newtype Pos = Pos (Int, Int)
  deriving (Eq, Show)

instance Num Pos where
  (Pos (x1, y1)) + (Pos (x2, y2)) = Pos (x1 + x2, y1 + y2)
  (Pos (x1, y1)) - (Pos (x2, y2)) = Pos (x1 - x2, y1 - y2)
  (Pos (x1, y1)) * (Pos (x2, y2)) = Pos (x1 * x2, y1 * y2)
  abs (Pos (x, y)) = Pos (abs x, abs y)
  signum (Pos (x, y)) = Pos (signum x, signum y)
  fromInteger n = Pos (fromInteger n, fromInteger n)

rotate90 :: Pos -> Pos
rotate90 (Pos (x, y)) = Pos (-y, x)

posX :: Pos -> Int
posX (Pos (x, _)) = x

posY :: Pos -> Int
posY (Pos (_, y)) = y

isSquare :: [String] -> (Pos, Pos) -> Bool
isSquare mapData (pos1, pos2)
  | any isNothing chars = False
  | otherwise = all ((== '#') . fromJust) chars
  where
    direction = pos2 - pos1
    directionRotated = rotate90 direction
    positions = [pos1, pos2, pos1 + directionRotated, pos2 + directionRotated]
    allLines = map ((mapData !?) . posY) positions
    chars = zipWith (\line pos -> (!? pos) =<< line) allLines (map posX positions)

checkSquare :: [String] -> Int -> Int -> Int -> Bool
checkSquare mapData index start check = isSquare mapData (Pos (start, index), Pos (check, index))

_countLine :: [String] -> Int -> Int -> Int
_countLine [] _ count = count
_countLine ([] : _) _ count = count
_countLine ([_] : _) _ count = count
_countLine mapData index count = count + sum validCorners
  where
    line = mapData !! index
    corners = combinations (getCorners line)
    validCorners = map (\(start, ends) -> length (filter (checkSquare mapData index start) ends)) corners

countLine :: [String] -> Int -> Int
countLine mapData index = _countLine mapData index 0

countSquares :: [String] -> Int
countSquares mapData = sum (map (countLine mapData) [0 .. (length mapData - 1)])

part1 :: Bool -> IO ()
part1 example = do
  content <- getInput example 1
  putStrLn ("Part 1: " ++ show (countSquares (lines content)))

getRotatedCorners :: Pos -> [String] -> [(Pos, Pos)]
getRotatedCorners pos@(Pos (x, y)) mapData = map (pos,) candidates
  where
    nextLines = drop (y + 1) (enumerate mapData)
    nextLinesCorners = concatMap (\(index, line) -> map (\c -> Pos (c, index)) (getCorners line)) nextLines
    candidates = filter (\(Pos (candX, _)) -> candX > x) nextLinesCorners

_countLine2 :: [String] -> Int -> Int -> Int
_countLine2 [] _ count = count
_countLine2 ([] : _) _ count = count
_countLine2 ([_] : _) _ count = count
_countLine2 mapData index count = count + sum validCorners
  where
    line = mapData !! index
    linePoints = map (flip (curry Pos) index) (getCorners line)
    corners = map (`getRotatedCorners` mapData) linePoints
    validCorners = map (length . filter (isSquare mapData)) corners

countLine2 :: [String] -> Int -> Int
countLine2 mapData index = _countLine mapData index 0 + _countLine2 mapData index 0

countSquares2 :: [String] -> Int
countSquares2 mapData = sum (map (countLine2 mapData) [0 .. (length mapData - 1)])

part2 :: Bool -> IO ()
part2 example = do
  content <- getInput example 2
  putStrLn ("Part 2: " ++ show (countSquares2 (lines content)))
