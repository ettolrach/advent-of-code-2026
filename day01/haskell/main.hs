module Main where

import Control.Arrow
import Data.List.NonEmpty (NonEmpty ((:|)), group1, head, length, nonEmpty, sort, sortBy, toList)
import qualified Data.List.NonEmpty as NonEmpty
import Prelude hiding (head, length)

-- list but guaranteed three elements.
data ThreeList a = ThreeList
    { fst' :: a
    , snd' :: a
    , thd' :: a
    , xs :: [a]
    }

-- take the first three and make a new list of those.
headThree :: ThreeList a -> [a]
headThree ThreeList{fst', snd', thd', xs} = fst' : snd' : thd' : []

fromListErroring :: [a] -> ThreeList a
fromListErroring (x : y : z : xs) =
    ThreeList
        { fst' = x
        , snd' = y
        , thd' = z
        , xs = xs
        }
fromListErroring _ = error "expected list to have three elements, but it had fewer"

parseLines :: String -> NonEmpty.NonEmpty Int
parseLines = fmap readInt . strList . lines
  where
    strList :: [String] -> NonEmpty.NonEmpty String
    strList (x : xs) = x :| xs
    strList _ = error "expected nonempty input"
    readInt :: String -> Int
    readInt = read

flipOrdering :: Ordering -> Ordering
flipOrdering EQ = EQ
flipOrdering LT = GT
flipOrdering GT = LT

go :: ((Int, Int) -> (Int, Int) -> Ordering) -> NonEmpty.NonEmpty Int -> Int
go sortKey =
    product
        . map fst
        . headThree -- get those three (ID, count) tuples.
        . fromListErroring -- parse that list to make sure we have three IDs.
        . toList -- make them a plain list again.
        . sortBy sortKey -- get them in the desired order (part 1 ascending, part 2 descending)
        . fmap (second length) -- count how many of each ID there are.
        . fmap (\xs -> (head xs, xs)) -- keep track of what kind of ID we're looking at.
        . group1 -- group them s.t. all equal elements become sublists.
        . sort -- sort them.

main :: IO ()
main =
    interact
        ( \s ->
            let p1 = show $ part1 s
                p2 = show $ part2 s
             in "part1: " ++ p1 ++ "\npart2: " ++ p2 ++ "\n"
        )
  where
    part1 :: String -> Int
    part1 = go (\a b -> flipOrdering $ compare (snd a) (snd b)) . parseLines
    part2 :: String -> Int
    part2 = go (\a b -> compare (snd a) (snd b)) . parseLines
