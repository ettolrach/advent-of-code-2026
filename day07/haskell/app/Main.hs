module Main where

import Prelude hiding (lex)
import Control.Arrow
import Data.Maybe (fromJust)
import Debug.Trace (trace)

import Data.Map (Map)
import qualified Data.Map as Map

type Coord = (Int, Int)
type Offset = (Int, Int)
type Location = String
data Position = At Coord | From Offset Location | Between Location Location
  deriving Show

parseLine :: String -> (Location, Position)
parseLine = go . words
  where
    readInt :: String -> Int
    readInt = read
    getUntil :: (a -> Bool) -> [a] -> ([a], [a])
    getUntil _ [] = ([], [])
    getUntil p (x : xs)
        | p x = ([], x : xs)
        | otherwise = first (x :) $ getUntil p xs
    treatNums :: String -> String
    treatNums ('+' : xs) = xs
    treatNums s = s
    parseNumTuple :: String -> (Int, Int)
    parseNumTuple s = let (x, rest) = getUntil (not . (flip elem) "0123456789-+") s in case rest of
      (',' : secondNum) -> ((readInt . treatNums) x, (readInt . treatNums) secondNum)
      s -> error $ "parse error, didn't expect string: " ++ s
    parsePosition :: [String] -> Position
    parsePosition [] = error "parse error"
    parsePosition ["at", xs] = At $ parseNumTuple xs
    parsePosition ["between", a, "and", b] = Between a b
    parsePosition [offset, "from", location] = From (parseNumTuple offset) location
    parsePosition _ = error "parse error"
    go :: [String] -> (Location, Position)
    go (s : "is" : xs) = (s, parsePosition xs)
    go _ = error "parse error"

parse :: String -> Map Location Position
parse = Map.fromList . map parseLine . lines

exitUnknown :: String -> Map Location Position -> Position
exitUnknown s r = case Map.lookup s r of
  Just x -> x
  Nothing -> error $ "failed to look up " ++ s ++ " in map"

resolve :: String -> Map Location Position -> Coord
resolve s r = case exitUnknown s r of
  (At (x, y)) -> (x, y)
  (Between a b) ->
    let (x1, y1) = resolve a r
        (x2, y2) = resolve b r
        (dx, dy) = ((abs (x1 - x2)) `div` 2, (abs (y1 - y2)) `div` 2)
    in (dx + (min x1 x2), dy + (min y1 y2))
  (From (dx, dy) a) -> let (x, y) = resolve a r in (x + dx, y + dy)

part1 :: Map Location Position -> Coord
part1 = resolve "SHOVEL"

part2 :: Map Location Position -> Coord
part2 = error "not yet done"

main :: IO ()
main = interact go
  where
    go :: String -> String
    go s =
      let parsed = parse s
          p1 = part1 parsed
          --p2 = part2 parsed
      in (show p1) ++ "\n" -- ++ (show p2) ++ "\n"
