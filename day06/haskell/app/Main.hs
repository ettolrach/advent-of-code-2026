module Main where

import Prelude hiding (lex)
import Control.Arrow
import Data.List (intersect)
import Data.Maybe (fromJust)

import Control.Monad.State
import Data.Map (Map)
import qualified Data.Map as Map

data Token = Dash | Comma | Number Int
type Id = Int
data Connection = Connection { here :: Id, connectedTo :: [Id] }

lex :: String -> [Token]
lex "" = []
lex ('-' : xs) = Dash : lex xs
lex (',' : xs) = Comma : lex xs
lex xs = let (numStr, rest) = getNums xs in Number (readInt numStr) : lex rest
  where
    readInt :: String -> Int
    readInt = read
    getUntil :: (a -> Bool) -> [a] -> ([a], [a])
    getUntil _ [] = ([], [])
    getUntil p (x : xs)
        | p x = ([], x : xs)
        | otherwise = first (x :) $ getUntil p xs
    getNums :: String -> (String, String)
    getNums = getUntil (not . flip elem "0123456789")

parse :: String -> [Connection]
parse = map (parseLine . lex) . lines
  where
    parseConnectedTo :: [Token] -> [Id]
    parseConnectedTo [] = error "parse error"
    parseConnectedTo (Comma : _) = error "parse error"
    parseConnectedTo (Dash : _ ) = error "parse error"
    parseConnectedTo [Number x] = [x]
    parseConnectedTo (Number x : Comma : xs) = x : parseConnectedTo xs
    parseLine :: [Token] -> Connection
    parseLine (Number id : Dash : xs) = Connection
      { here = id
      , connectedTo = parseConnectedTo xs 
      }
    parseLine _ = error "parse error"

buildMap :: [Connection] -> Map Id [Id]
buildMap = ((flip execState) Map.empty) . go
  where
    updateOthers :: Id -> [Id] -> State (Map Id [Id]) ()
    updateOthers _ [] = return ()
    updateOthers thisId (x:xs) = do
      modify $ Map.adjust (thisId :) x
      updateOthers thisId xs
    go :: [Connection] -> State (Map Id [Id]) ()
    go [] = return ()
    go (Connection { here, connectedTo } : xs) = do
      updateOthers here connectedTo
      modify $ Map.insert here connectedTo
      go xs

corners :: Map Id [Id] -> [(Id, [Id])]
corners = Map.toList . Map.filter (\x -> length x == 2)

firstTwo :: [a] -> (a, a)
firstTwo [x, y] = (x, y)
firstTwo _ = error "unexpected status of map"

getDiagonal :: Map Id [Id] -> (Id, [Id]) -> [Id]
getDiagonal connMap (currId, neighbours) =
    let (a, b) = (firstTwo neighbours)
        nextOne = head (neighbourIntersection connMap currId neighbours)
    in go connMap a b (nextOne, fromJust $ Map.lookup nextOne connMap)
  where
    neighbourIntersection :: Map Id [Id] -> Id -> [Id] -> [Id]
    neighbourIntersection connMap toExclude = uncurry intersect . firstTwo . map (\x -> filter (/= toExclude) . fromJust $ Map.lookup x connMap)
    go :: Map Id [Id] -> Id -> Id -> (Id, [Id]) -> [Id]
    go connMap prev1 prev2 (currId, neighbours) =
        let (nextTo1, nextTo2) = firstTwo $ filter ((flip elem) [prev1, prev2]) neighbours
            nextDiagElem = head $ neighbourIntersection connMap currId [nextTo1, nextTo2]
        in nextDiagElem : go connMap nextTo1 nextTo2 (nextDiagElem, (fromJust $ Map.lookup nextDiagElem connMap))

part1 :: Map Id [Id] -> Id
part1 connMap =
    let diagonal = getDiagonal connMap . head . corners $ connMap
        diagLength = length diagonal
    in diagonal !! (length diagonal `div` 2)

main :: IO ()
main = interact go
  where
    parsed :: String -> Map Id [Id]
    parsed = buildMap . parse
    go :: String -> String
    go = (++ "\n") . show . part1 . parsed
