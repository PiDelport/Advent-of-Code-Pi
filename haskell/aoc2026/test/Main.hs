module Main (main) where

import qualified Day1DustyShed as Day1

-- XXX: Use "cabal run aoc2026-test", not "cabal test".

main :: IO ()
main = do
  putStrLn ""
  putStrLn "Advent of Code 2026!"

  day 1 "Dusty Shed" Day1.test1 Day1.test2

  putStrLn ""
 where
  day :: (Show a) => Int -> String -> a -> a -> IO ()
  day n label part1 part2 =
    (putStrLn . unwords)
      ["Day " <> show n <> " (" <> label <> "):", show part1, show part2]
