{-# OPTIONS_GHC -Wall #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

{- HLINT ignore "Use Down" -}

module Day02 where

import Data.Functor ((<&>))
import Data.List (sortBy)
import Data.Ord (comparing)
import Text.Printf (printf)

next :: [Char] -> Char -> (Int, [Char])
next curr c =
    ( consumed
    , drop consumed curr
    )
  where
    consumed =
        length $
            takeWhile
                (\(idx, c') -> idx == 0 || c /= c')
                (zip [0 ..] curr)

seq0 :: [Char]
seq0 = cycle "roygbv" -- cspell:disable-line

solve1 :: String -> Int
solve1 =
    sum
        . fst
        . foldl
            ( \(ns, seq1) c ->
                let (n, seq2) = next seq1 c
                 in (n : ns, seq2)
            )
            ([], seq0)

solve2 :: String -> Int
solve2 inp =
    solve1 $
        map fst $
            (sortBy . flip . comparing) snd $
                map
                    ( \c ->
                        let (x, _) =
                                next seq0 c
                         in (c, x)
                    )
                    inp

readLines :: FilePath -> IO [String]
readLines str = readFile str <&> lines

handleLine :: String -> IO ()
handleLine line =
    printf
        "%-8s => (%d, %d)\n"
        line
        (solve1 line)
        (solve2 line)

main :: IO ()
main =
    readLines "../inputs/Day02.txt"
        >>= mapM_ handleLine
