{-# OPTIONS_GHC -Wall #-}

module Day01 where

import Data.Bool (bool)
import Data.Function ((&))
import Data.List (sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Tuple (swap)
import System.IO (readFile')

count1 :: (Ord k) => k -> Map k Integer -> Map k Integer
count1 k m =
    case Map.lookup k m of
        Nothing -> Map.insert k 1 m
        Just n -> Map.insert k (n + 1) m

countOccurrences :: (Ord k) => [k] -> Map k Integer
countOccurrences = foldr count1 Map.empty

solve :: [Char] -> Bool -> Integer
solve out sortDesc =
    out
        & lines
        & map read
        & countOccurrences
        & Map.toList
        & map swap
        & sortBy (bool id flip sortDesc compare)
        & map snd
        & take 3
        & product

main :: IO ()
main = do
    out <- readFile' "../inputs/Day01.txt"

    let answer1 = solve out True
    putStrLn ("Part1: " <> show answer1)

    let answer2 = solve out False
    putStrLn ("Part2: " <> show answer2)