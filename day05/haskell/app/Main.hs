module Main where

import Control.Arrow
import Control.Monad
import Control.Monad.State
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (sort)
import Data.List.NonEmpty (group, head)
import Data.Maybe (mapMaybe)
import Prelude hiding (head, lex)

data Token = LBracket | RBracket | Number Int | Asterisk | Slash | Arrow | Bksp | Oct

readInt :: String -> Int
readInt = read

parseUntil :: (Char -> Bool) -> String -> (String, String)
parseUntil _ "" = ("", "")
parseUntil p (x : xs)
    | p x = ("", x : xs)
    | otherwise = first (x :) $ parseUntil p xs

-- only operates on a single button, split at space first!
lex :: String -> [Token]
lex "" = []
lex ('[' : xs) = LBracket : lex xs
lex (']' : xs) = RBracket : lex xs
lex ('*' : xs) = Asterisk : lex xs
lex ('/' : xs) = Slash : lex xs
lex ('-' : '>' : xs) = Arrow : lex xs
lex ('b' : 'k' : 's' : 'p' : xs) = Bksp : lex xs
lex ('o' : 'c' : 't' : xs) = Oct : lex xs
lex xs = let (num, rest) = lexNum xs in Number num : lex rest
  where
    lexNum :: String -> (Int, String)
    lexNum = first readInt . parseUntil (not . flip elem "0123456789")

data Button where
    Num :: Int -> Button
    Mul :: Int -> Button
    Div :: Int -> Button
    Subst :: Int -> Int -> Button
    Octal :: Button
    Backspace :: Button

subst :: Int -> Int -> Int -> Int
subst 0 toReplace with = 0
subst x toReplace with = replacedDigit + 10 * subst (x `div` 10) toReplace with
  where
    thisDigit :: Int
    thisDigit = x `mod` 10
    replacedDigit :: Int
    replacedDigit
        | thisDigit == toReplace = with
        | otherwise = thisDigit

oct :: Int -> Int
oct 0 = 0
oct x = let (a, b) = x `divMod` 8 in b + 10 * oct a

apply :: Int -> Button -> Int
apply 0 (Num y) = y
apply x (Num y) = x * 10 + y
apply 0 (Mul y) = 0
apply x (Mul y) = x * y
apply 0 (Div y) = 0
apply x (Div y)
    | y == 0 = error "something bad happened"
    | otherwise = x `div` y
apply 0 (Subst a b)
    | a == 0 = b
    | otherwise = 0
apply x (Subst a b) = subst x a b
apply x Octal = oct x
apply x Backspace = x `div` 10

applyAll :: [Button] -> Int
applyAll = go 0
  where
    go :: Int -> [Button] -> Int
    go prev [] = prev
    go prev (x : xs) = go (apply prev x) xs

apply2 :: Int ->  Button -> Maybe Int
apply2 x = mfilter (< 10000) . Just . apply x

startsWithAChange :: [Button] -> Bool
startsWithAChange [] = False
startsWithAChange (Num y : xs) = True
startsWithAChange (Mul y : xs) = False
startsWithAChange (Div y : xs) = False
startsWithAChange (Subst 0 b : xs) = True
startsWithAChange (Subst a b : xs) = False
startsWithAChange (Octal : xs) = False
startsWithAChange (Backspace : xs) = False

sumUnique :: [Int] -> Int
sumUnique = sum . map head . group . sort

part1 :: [Button] -> Int
part1 = sumUnique . map applyAll . buttonCombinations
  where
    buttonCombinations :: [Button] -> [[Button]]
    buttonCombinations bs = filter startsWithAChange $ concatMap (`replicateM` bs) [0 .. 3]

part2 :: [Button] -> Int
part2 bs = IntSet.foldl' (+) 0 . fst . execState go $ (IntSet.singleton 0, IntSet.singleton 0)
  where
    expandToVisit :: IntSet -> IntSet
    expandToVisit = IntSet.fromList
        . concatMap (flip mapMaybe bs . apply2)
        . IntSet.toList
    go :: State (IntSet, IntSet) ()
    go = do
        (visited, toVisit) <- get
        let new = IntSet.difference (expandToVisit toVisit) visited
        unless (IntSet.null new) $ do
            put (IntSet.union visited new, new)
            go

parse :: String -> [Button]
parse = map parseButton . words
  where
    parseInner :: [Token] -> Button
    parseInner (Asterisk : Number x : RBracket : xs) = Mul x
    parseInner (Number x : RBracket : xs) = Num x
    parseInner (Number x : Arrow : Number y : RBracket : xs) = Subst x y
    parseInner (Slash : Number x : RBracket : xs) = Div x
    parseInner (Oct : RBracket : xs) = Octal
    parseInner (Bksp : RBracket : xs) = Backspace
    parseInner _ = error "parseError"
    parseTokens :: [Token] -> Button
    parseTokens (LBracket : xs) = parseInner xs
    parseTokens _ = error "parseError"
    parseButton :: String -> Button
    parseButton = parseTokens . lex

main :: IO ()
main = interact go
  where
    calculate :: ([Button] -> Int) -> [Button] -> String
    calculate f = (++ "\n") . show . f
    go :: String -> String
    go s = let parsed = parse s in calculate part1 parsed ++ calculate part2 parsed
