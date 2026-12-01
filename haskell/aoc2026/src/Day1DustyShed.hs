module Day1DustyShed (
  ID,
  example,
  input,
  solution1,
  test1,
  solution2,
  test2,
) where

import Data.Function ((&))
import Data.List (sortOn)

import Data.IntMap.Strict qualified as IM

import Base (unsafeParseInput, (===))

type ID = Int

-- >>> example
-- [57,57,55,57,76,78,57,45,43,78,43,76,43,78,57,45,57,76,43,43,76]
example :: [ID]
example = unsafeParseInput "day-01-example.txt"

input :: [ID]
input = unsafeParseInput "day-01-input.txt"

-- * Part 1

-- >>> histogram example
-- fromList [(43,5),(45,2),(55,1),(57,6),(76,4),(78,3)]
histogram :: [ID] -> IM.IntMap Integer
histogram ids = IM.fromListWith (+) [(i, 1) | i <- ids]

-- >>> sortFrequency example
-- [55,45,78,76,43,57]
sortFrequency :: [ID] -> [ID]
sortFrequency ids =
  histogram ids
    & IM.toAscList
    & sortOn snd
    & map fst

-- >>> mostCommon 3 example
-- [57,43,76]
mostCommon :: Int -> [ID] -> [ID]
mostCommon n ids =
  sortFrequency ids
    & reverse
    & take n

-- >>> solution1 example
-- 186276
solution1 :: [ID] -> Int
solution1 = product . mostCommon 3

-- >>> test1
-- [186276,273992372]
test1 :: [Int]
test1 =
  [ solution1 example === 186276
  , solution1 input === 273992372
  ]

-- * Part 2

-- >>> leastCommon 3 example
-- [55,45,78]
leastCommon :: Int -> [ID] -> [ID]
leastCommon n ids =
  sortFrequency ids
    & take n

-- >>> solution2 example
-- 193050
solution2 :: [ID] -> Int
solution2 = product . leastCommon 3

-- >>> test2
-- [193050,100606968]
test2 :: [Int]
test2 =
  [ solution2 example === 193050
  , solution2 input === 100606968
  ]
