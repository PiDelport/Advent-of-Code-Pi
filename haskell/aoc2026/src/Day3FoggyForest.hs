module Day3FoggyForest (
  Grid,
  example1,
  example2,
  input,
  solution1,
  test1,
  solution2,
  test2,
  -- Slow, naive solutions.
  solution1_slow,
  test1_slow,
  solution2_slow,
  test2_slow,
) where

import Data.Array.IArray (Array, IArray (..), Ix (..), array, genArray, (!), (!?))
import Data.List (nub)
import Data.Maybe (fromMaybe)

import Base (unsafeReadInputBlocks, (~~))

-- We identify a sub-square as a (Row, Col) offset plus a size.
type Row = Int
type Col = Int
type Pos = (Row, Col)

type Size = Int

type Grid a = Array Pos a

example1 :: [Grid Bool]
example1 = (map parseGrid . unsafeReadInputBlocks) "day-03-example1.txt"

example2 :: [Grid Bool]
example2 = (map parseGrid . unsafeReadInputBlocks) "day-03-example2.txt"

input :: [Grid Bool]
input = (map parseGrid . unsafeReadInputBlocks) "day-03-input.txt"

parseGrid :: [String] -> Grid Bool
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

isValidSubSquare :: Grid Bool -> Pos -> Size -> Bool
isValidSubSquare grid (row, col) size
  | inRange (bounds grid) (row, col)
  , inRange (bounds grid) (row + size, col + size)
  , 0 < size =
      True
  | otherwise = False

-- >>> example = head example1
-- >>> map (checkSimpleSquare example (0,0)) [1..4]
-- [0,0,0,1]
checkSimpleSquare :: Grid Bool -> Pos -> Size -> Int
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
sumSquares :: (Grid Bool -> Pos -> Size -> Int) -> Grid Bool -> Int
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

solution1_slow :: Grid Bool -> Int
solution1_slow = sumSquares checkSimpleSquare

-- >>> test1_slow
-- [[1,1,1,1,2,2,2,2,5,30],[347]]
test1_slow :: [[Int]]
test1_slow =
  [ map solution1_slow example1 ~~ [1, 1, 1, 1, 2, 2, 2, 2, 5, 30]
  , map solution1_slow input ~~ [347]
  ]
    ~~ [ map solution1 example1 ~~ [1, 1, 1, 1, 2, 2, 2, 2, 5, 30]
       , map solution1 input ~~ [347]
       ]

-- * Part 2

-- >>> examples = take 3 example2
-- >>> (\example -> map (checkSimpleSquare example (0,0)) [1..4]) <$> examples
-- [[0,0,0,1],[0,0,0,0],[0,0,0,0]]

{- |  Check all rotations of a sub-square.

Note: 'checkSimpleSquare' is a special case of this, with @r@ = 0.
-}
checkRotatedSquares :: Grid Bool -> Pos -> Size -> Int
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

solution2_slow :: Grid Bool -> Int
solution2_slow = sumSquares checkRotatedSquares

-- >>> test2
-- [[1,1,1,1,6,6,5,196],[1579]]
test2_slow :: [[Int]]
test2_slow =
  [ map solution2_slow example2 ~~ [1, 1, 1, 1, 6, 6, 5, 196]
  , map solution2_slow input ~~ [1579]
  ]

-- * Optimisation

type SkipGrid = Grid [(Row, Col)]

{- | Generate a pair of "skip" lookup grids.

Each element of the row skip grid contains a list of the earlier indices on the
same row that contain a tree (likewise for the columns skip grid).
-}
skipGrids :: Grid Bool -> (SkipGrid, SkipGrid)
skipGrids grid = (rowSkips, colSkips)
 where
  rowSkips = genSkips (\(row, col) -> (row, col - 1))
  colSkips = genSkips (\(row, col) -> (row - 1, col))

  -- 'prevIndex' determines whether this generates a row or column skip grid.
  genSkips prevIndex = skips
   where
    skips =
      genArray
        (bounds grid)
        ( \ix ->
            -- 'here' is the current index, if it's a tree (otherwise, skip).
            -- 'prev' skips to the previously-calculated skip list.
            let here = [ix | grid ! ix]
                prev = fromMaybe [] (skips !? prevIndex ix)
             in here ++ prev
        )

skipGrids' :: Grid Bool -> (Grid [Col], Grid [Row])
skipGrids' grid = (rowSkips, colSkips)
 where
  rowSkips = genSkips (\(r, c) -> (c, (r, c - 1)))
  colSkips = genSkips (\(r, c) -> (r, (r - 1, c)))

  -- For each index, 'calc' should return:
  -- 1. An appropriate representation of the index (its row or column).
  -- 2. Which previously-calculated grid entry to skip to.
  genSkips :: (Pos -> (a, Pos)) -> Grid [a]
  genSkips calc = skips
   where
    skips =
      genArray
        (bounds grid)
        ( \ix ->
            -- 'here' is the current index, if it's a tree (otherwise, skip).
            -- 'prev' skips to the previously-calculated skip list.
            let (v, ix') = calc ix
                here = [v | grid ! ix]
                prev = fromMaybe [] (skips !? ix')
             in here ++ prev
        )

{- | Measure a skew relative to diagonal.

 * @0@ means evenly diagonal (perpendicular to line formed by @row == col@).
 * @-n@ skews more towards row.
 * @+n@ skews more towards column.
-}
diagonalSkew :: Pos -> Pos -> Int
diagonalSkew (r1, c1) (r2, c2) = (r1 - r2) + (c1 - c2)

{- | Zip two skip grid "rays" down to candidate diagonals.

This assumes the rays are as looked up from the row / column skip grids,
monotonically approaching their respective axes.

>>> zipDiagonals [(5, c) | c <- [4,3,1]] [(r, 5) | r <- [4,2,1]]
[((5,4),(4,5)),((5,1),(1,5))]

TODO: Simplify to zip based on simpler distance metric.
-}
zipDiagonals :: [Pos] -> [Pos] -> [(Pos, Pos)]
zipDiagonals (r : rowRay) (c : colRay) =
  case (diagonalSkew r c) `compare` 0 of
    EQ -> (r, c) : zipDiagonals rowRay colRay -- Diagonal candidate.
    LT -> zipDiagonals (r : rowRay) colRay -- Skews towards row: advance column ray.
    GT -> zipDiagonals rowRay (c : colRay) -- Skews towards column: advance row ray.
zipDiagonals _ _ = []

{- | Find all simple squares in a grid.

Return squares as pairs of opposing vertices, furthest from and nearest to
the origin.
-}
findSimpleSquares :: Grid Bool -> (SkipGrid, SkipGrid) -> [(Pos, [Pos])]
findSimpleSquares grid (rowSkips, colSkips) =
  [(ix, squares ix) | ix <- indicesToCheck]
 where
  -- Instead of @indices grid@, we want to skip the first row / column. We can also skip outermost non-trees.
  _indicesToCheck =
    let ((r, c), upper) = bounds grid
        ixs = range ((r + 1, c + 1), upper)
     in filter (grid !) ixs

  -- Alternatively, as a further optimisation, we can use one of the skip lists
  -- for the initial indices. (This checks the indices in the opposite order,
  -- but shouldn't change the result.)
  indicesToCheck =
    let ((firstRow, _), (lastRow, lastCol)) = bounds grid
     in [ ix
        | row <- [lastRow, lastRow - 1 .. firstRow + 1]
        , let rowRay = rowSkips ! (row, lastCol)
        , ix <- rowRay
        ]

  -- Find candidates at index.
  --
  -- Assuming ix is a tree, ix should be the first entry in both skip
  -- rays, so skip it. (We don't want to count single trees as squares.)
  --
  -- Successful candidates will have 3 outer vertices of a square.
  candidates :: Pos -> [(Pos, Pos)]
  candidates ix =
    zipDiagonals
      (drop 1 $ rowSkips ! ix)
      (drop 1 $ colSkips ! ix)

  -- Find squares at index, as list of opposite vertices towards origin.
  squares :: Pos -> [Pos]
  squares ix =
    [ ix'
    | ((_, c), (r, _)) <- candidates ix
    , let ix' = (r, c) -- Final vertex to check.
    , grid ! ix'
    ]

-- | Just count 'findSimpleSquares'.
countSimpleSquares :: Grid Bool -> (SkipGrid, SkipGrid) -> Int
countSimpleSquares grid skips =
  sum [length squares | (_, squares) <- findSimpleSquares grid skips]

solution1 :: Grid Bool -> Int
solution1 grid = countSimpleSquares grid (skipGrids grid)

-- >>> test1
-- [[1,1,1,1,2,2,2,2,5,30],[347]]
test1 :: [[Int]]
test1 =
  [ map solution1 example1 ~~ [1, 1, 1, 1, 2, 2, 2, 2, 5, 30]
  , map solution1 input ~~ [347]
  ]

{- | Zip two skip grid "rays" to candidate square rotations.

This assumes the rays are in an "L" shape.
-}
zipRotations :: Pos -> Int -> [Col] -> [Row] -> [Int]
zipRotations (r, c) limit = go
 where
  go
    rowRay@(c' : rowRayTail)
    colRay@(r' : colRayTail)
      | let rowDiff = (r - r')
            colDiff = (c - c')
      , rowDiff < limit
      , colDiff < limit =
          case rowDiff `compare` colDiff of
            EQ -> rowDiff : go rowRayTail colRayTail -- Rotation candidate.
            LT -> go rowRay colRayTail -- Column difference (row ray progress) further: advance column ray.
            GT -> go rowRayTail colRay -- Row difference (column ray progress) further: advance row ray.
  go _ _ = []

findRotatedSquares :: Grid Bool -> (Grid [Col], Grid [Row]) -> [(Pos, [(Int, [Int])])]
findRotatedSquares grid (rowSkips, colSkips) =
  [(ix, squares ix) | ix <- indicesToCheck]
 where
  indicesToCheck =
    let ((r, c), upper) = bounds grid
     in range ((r + 1, c + 1), upper)

  -- Squares at given position, as list of pairs of size and rotation.
  squares :: Pos -> [(Int, [Int])]
  squares ix@(r, c) =
    [ (size, rotations)
    | size <- [1 .. limit]
    , let candidates =
            -- Successful candidates have first two vertices in clockwise order checked.
            zipRotations
              ix
              size
              (rowSkips ! ix)
              (colSkips ! (r, c - size)) -- Rays in "L" shape.
    , let rotations =
            -- Check remaining two vertices of candidates.
            filter (checkRot size) candidates
    , not (null rotations)
    ]
   where
    -- Size limit: distance to nearest axis.
    limit :: Int =
      let ((r0, c0), _) = bounds grid
       in min (r - r0) (c - c0)

    checkRot size rot =
      let ix3 = (r - size, c - size + rot) -- Third vertex.
          ix4 = (r - size + rot, c) -- Fourth vertex.
       in grid ! ix3 && grid ! ix4

countRotatedSquares :: Grid Bool -> (Grid [Col], Grid [Row]) -> Int
countRotatedSquares grid skips =
  sum
    [ length rotations
    | (_, sizes) <- findRotatedSquares grid skips
    , (_, rotations) <- sizes
    ]

solution2 :: Grid Bool -> Int
solution2 grid = countRotatedSquares grid (skipGrids' grid)

-- >>> test2
-- [[1,1,1,1,6,6,5,196],[1579]]
test2 :: [[Int]]
test2 =
  [ map solution2 example2 ~~ [1, 1, 1, 1, 6, 6, 5, 196]
  , map solution2 input ~~ [1579]
  ]
