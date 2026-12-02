module Day2FulminatingFarmland (
  Waypoint,
  Program,
  Distance,
  example1,
  example2,
  input,
  solution1,
  test1,
  solution2,
  test2,
) where

import Data.List (elemIndex, nub, sortOn)
import Data.Maybe (fromMaybe)

import Base (unsafeReadInputLines, (~~))

-- | One of "roygbv".
type Waypoint = Char

type Program = [Waypoint]

type Distance = Int

-- >>> example1
-- ["roygbv","vbgyor","vvvvvv"]
example1 :: [Program]
example1 = unsafeReadInputLines "day-02-example1.txt"

-- >>> example2
example2 :: [Program]
example2 = unsafeReadInputLines "day-02-example2.txt"

input :: [Program]
input = unsafeReadInputLines "day-02-input.txt"

-- * Part 1

waypoints :: [Waypoint]
waypoints = "roygbv"

cycleSize :: Distance
cycleSize = length waypoints

{- | Interpret waypoint as offset from @r@.

>>> map offsetFromR waypoints
>>> map offsetFromR "x"
[0,1,2,3,4,5]
offsetFromOrigin: invalid waypoint
-}
offsetFromR :: Waypoint -> Distance
offsetFromR p = fromMaybe invalid (elemIndex p waypoints)
 where
  invalid = error "offsetFromOrigin: invalid waypoint"

{- | Offset of next waypoint (of nonzero distance) relative to current one.

>>> map (offset 'r') waypoints
[6,1,2,3,4,5]
>>> map (offset 'o') waypoints
[5,6,1,2,3,4]
-}
offset :: Waypoint -> Waypoint -> Distance
offset current next = wrap $ offsetFromR next - offsetFromR current
 where
  wrap d = (d - 1) `mod` cycleSize + 1

solution1 :: Program -> Distance
solution1 program = totalDistance
 where
  (_, totalDistance) = foldl' step ('r', 0) program

  step :: (Waypoint, Distance) -> Waypoint -> (Waypoint, Distance)
  step (current, traveled) next = (next, traveled + offset current next)

-- >>> test1
-- [[16,11,30,35],[3697]]
test1 :: [[Distance]]
test1 =
  [ map solution1 example1 ~~ [16, 11, 30, 35]
  , map solution1 input ~~ [3697]
  ]
    ~~ [ map solution1' example1
       , map solution1' input
       ]

-- * Part 2

{- | Rearrange program to maximise distance traveled.

The Elves' strategy sorts the program instructions in continuous runs of the
same waypoint, while maximising the distance between each run. We can do this by
starting with @r@ and then working backwards through the rest.

>>> rearrangeFurthest "vrvbvg"
"rvvvbg"
-}
rearrangeFurthest :: Program -> Program
rearrangeFurthest = sortOn (negate . offset 'r')

solution2 :: Program -> Distance
solution2 = solution1 . rearrangeFurthest

-- >>> test2
-- [[32,33,55,103],[6109]]
test2 :: [[Distance]]
test2 =
  [ map solution2 example2 ~~ [32, 33, 55, 103]
  , map solution2 input ~~ [6109]
  ]
    ~~ [ map solution2' example2 ~~ [32, 33, 55, 103]
       , map solution2' input ~~ [6109]
       ]

-- * Simplification

-- | Simplify Part 1 by computing pairwise offsets separately, and summing.
solution1' :: Program -> Distance
solution1' program = sum $ zipWith offset ('r' : program) program

-- | Simplify Part 2 by factoring out the repeats.
solution2' :: Program -> Distance
solution2' program = solution1' program' + (cycleSize * repeats)
 where
  program' = rearrangeFurthest (nub program)
  repeats = length program - length program'
