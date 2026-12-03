module Day3FoggyForest (
  Grid,
  example1,
  example2,
  input,
  solution1,
  test1,
  solution2,
  test2,
) where

import Data.Array (Array, array, bounds, inRange, (!))

import Base (unsafeReadInputBlocks, (~~))
import Data.List (nub)

-- We identify a sub-square as a (Row, Col) offset plus a size.
type Row = Int
type Col = Int
type Size = Int

type Grid = Array (Row, Col) Bool

example1 :: [Grid]
example1 = (map parseGrid . unsafeReadInputBlocks) "day-03-example1.txt"

example2 :: [Grid]
example2 = (map parseGrid . unsafeReadInputBlocks) "day-03-example2.txt"

input :: [Grid]
input = (map parseGrid . unsafeReadInputBlocks) "day-03-input.txt"

parseGrid :: [String] -> Grid
parseGrid rows =
  array
    ((0, 0), (rowCount - 1, colCount - 1))
    [ ((i, j), isTree char)
    | (i, row) <- zip [0 ..] rows
    , (j, char) <- zip [0 ..] row
    ]
 where
  rowCount = length rows
  colCount = case nub (map length rows) of
    [count] -> count
    counts -> error ("parseGrid: got more than one column count: " <> show counts)

  isTree '#' = True
  isTree '.' = False
  isTree c = error ("parseGrid: unexpected character " <> show c)

-- * Part 1

isValidSubSquare :: Grid -> (Row, Col) -> Size -> Bool
isValidSubSquare grid (row, col) size
  | inRange (bounds grid) (row, col)
  , inRange (bounds grid) (row + size, col + size)
  , 0 < size =
      True
  | otherwise = False

-- >>> example = head example1
-- >>> map (checkSimpleSquare example (0,0)) [1..4]
-- [0,0,0,1]
checkSimpleSquare :: Grid -> (Row, Col) -> Size -> Int
checkSimpleSquare grid (row, col) s
  | not (isValidSubSquare grid (row, col) s) =
      error ("checkSimpleSquare: invalid sub-square " <> show ((row, col), s))
  | grid ! (row + 0, col + 0)
  , grid ! (row + 0, col + s)
  , grid ! (row + s, col + 0)
  , grid ! (row + s, col + s) =
      1
  | otherwise =
      0

-- | Sum the result of checking all grid sub-squares with the given function.
sumSquares :: (Grid -> (Row, Col) -> Size -> Int) -> Grid -> Int
sumSquares checkSubSquare grid =
  sum
    [ checkSubSquare grid (row, col) size
    | let ((row0, col0), (rowN, colN)) = bounds grid
          rows = rowN - row0
          cols = colN - col0
    , row <- [row0 .. rowN - 1]
    , col <- [col0 .. colN - 1]
    , size <- [1 .. min (rows - row) (cols - col)]
    ]

solution1 :: Grid -> Int
solution1 = sumSquares checkSimpleSquare

-- >>> test1
-- [[1,1,1,1,2,2,2,2,5,30],[347]]
test1 :: [[Int]]
test1 =
  [ map solution1 example1 ~~ [1, 1, 1, 1, 2, 2, 2, 2, 5, 30]
  , map solution1 input ~~ [347]
  ]

-- * Part 2

-- >>> examples = take 3 example2
-- >>> (\example -> map (checkSimpleSquare example (0,0)) [1..4]) <$> examples
-- [[0,0,0,1],[0,0,0,0],[0,0,0,0]]

{- |  Check all rotations of a sub-square.

Note: 'checkSimpleSquare' is a special case of this, with @r@ = 0.
-}
checkRotatedSquares :: Grid -> (Row, Col) -> Size -> Int
checkRotatedSquares grid (row, col) s
  | not (isValidSubSquare grid (row, col) s) =
      error ("checkRotatedSquares: invalid sub-square " <> show ((row, col), s))
  | otherwise =
      sum (checkRotation <$> [0 .. s - 1])
 where
  -- Check the given clockwise rotation.
  checkRotation r
    | not (0 <= r && r < s) =
        error ("checkRotation: invalid rotation " <> show r)
    | grid ! (row + 0 + 0, col + 0 + r)
    , grid ! (row + 0 + r, col + s + 0)
    , grid ! (row + s - r, col + 0 + 0)
    , grid ! (row + s + 0, col + s - r) =
        1
    | otherwise =
        0

solution2 :: Grid -> Int
solution2 = sumSquares checkRotatedSquares

-- >>> test2
-- [[1,1,1,1,6,6,5,196],[1579]]
test2 :: [[Int]]
test2 =
  [ map solution2 example2 ~~ [1, 1, 1, 1, 6, 6, 5, 196]
  , map solution2 input ~~ [1579]
  ]
