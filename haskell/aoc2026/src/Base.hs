module Base (
  unsafeReadInputLines,
  unsafeParseInputWith,
  unsafeParseInput,
  (===),
) where

import GHC.IO.Unsafe (unsafePerformIO)

import System.FilePath
import System.IO (readFile')

-- * Input data helpers

basePath :: String
basePath = "inputs/2026"

unsafeReadInputLines :: FilePath -> [String]
unsafeReadInputLines filename =
  (lines . unsafePerformIO . readFile')
    (basePath </> filename)

unsafeParseInputWith :: (String -> a) -> FilePath -> [a]
unsafeParseInputWith parse filename =
  map parse $ unsafeReadInputLines filename

unsafeParseInput :: (Read a) => FilePath -> [a]
unsafeParseInput = unsafeParseInputWith read

-- * Interactive testing helpers

(===) :: (Eq a, Show a) => a -> a -> a
x === y
  | x == y = x
  | otherwise = error ("error: " <> show x <> " =/= " <> show y)

infix 4 ===
