module Base (
  unsafeReadInputLines,
  unsafeParseInputWith,
  unsafeParseInput,
  unsafeReadInputBlocks,
  (~~),
) where

import Data.List (unfoldr)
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
unsafeParseInputWith parse = map parse . unsafeReadInputLines

unsafeParseInput :: (Read a) => FilePath -> [a]
unsafeParseInput = unsafeParseInputWith read

-- | Read input as blocks separated by empty lines
unsafeReadInputBlocks :: FilePath -> [[String]]
unsafeReadInputBlocks = blocks . unsafeReadInputLines

-- | Split input into newline-separated blocks (analogous to 'words').
blocks :: [String] -> [[String]]
blocks = unfoldr step
 where
  step xs = case break null (dropWhile null xs) of
    ([], []) -> Nothing
    (block, rest) -> Just (block, rest)

(~~) :: (Eq a, Show a) => a -> a -> a
x ~~ y
  | x == y = x
  | otherwise = error ("error: " <> show x <> " ≠ " <> show y)

infixr 4 ~~
