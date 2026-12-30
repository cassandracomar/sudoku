-- | calculate region summaries by parallelizing across one lane for every cell in the region
module Sudoku.Lanes where

import Data.Simdy.Bits (Boolean)
import GHC.Word (Word16)
import Sudoku.Cell (Cell)

import Data.Vector.Unboxed qualified as VU

class (Boolean v) => Lanes v where
    loadRow :: VU.Vector (Cell a) -> Int -> v
    fromLanes :: (Int -> Word16) -> v
    nonZero :: v -> v
    spread :: v -> v
    clearLowest :: v -> v
    dropLanes :: Int -> v -> v
    lane :: Int -> v -> Word16
