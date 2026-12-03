module Main (main) where

import qualified Day1DustyShed as Day1
import qualified Day2FulminatingFarmland as Day2
import qualified Day3FoggyForest as Day3

-- XXX: Use "cabal run aoc2026-test", not "cabal test".

main :: IO ()
main = do
  putStrLn ""
  putStrLn "Advent of Code 2026!"

  day 1 "Dusty Shed" Day1.test1 Day1.test2
  day 2 "Fulminating Farmland" Day2.test1 Day2.test2
  day 3 "Foggy Forest" Day3.test1 Day3.test2

  putStrLn ""
 where
  day :: (Show a) => Int -> String -> a -> a -> IO ()
  day n label part1 part2 =
    (putStrLn . unwords)
      ["Day " <> show n <> " (" <> label <> "):", show part1, show part2]
