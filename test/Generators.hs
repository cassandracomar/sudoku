-- | generators for pieces of a grid
module Generators (genCell, genCells, mkGridOf, showCells) where

import Control.Lens
import Control.Monad (replicateM)
import Data.Default (Default (def))
import Sudoku.Cell (Cell (Possibly), CellSet (CellSet), Digit, mkCell, mkKnown, _CellSet, _Known, _Possibly)
import Sudoku.Grid (Grid, grid, size)
import Test.Falsify (Gen)

import Data.Vector.Unboxed qualified as VU
import Data.Word16Set qualified as BS
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range

{- | any cell at all, including ones with no candidates left. `Gen.frequency` shrinks towards the start of the list, so
counterexamples end up as mostly blank grids containing only the cells that matter.
-}
genCell :: Gen (Cell Digit)
genCell =
    Gen.frequency
        [ (1, pure mkCell)
        , (4, possibly <$> Gen.inRange (Range.inclusive (allDigits, 0)))
        , (2, mkKnown <$> genDigit)
        , -- the generator above rarely produces these two
          (1, possibly . BS.getBits . BS.singleton <$> genDigit)
        , (1, pure (possibly 0))
        ]
  where
    genDigit = Gen.inRange (Range.enum (minBound, maxBound))
    allDigits = BS.getBits (BS.fromList [minBound .. maxBound @Digit])
    possibly = Possibly . CellSet . BS.BitSet

{- | enough cells to fill a grid, in row-major order. each cell is independent of the others, so the result usually
breaks the rules of sudoku. that's fine for summaries, which have to be right for any grid, but testing that a strategy
only removes impossible candidates needs grids that have a solution.
-}
genCells :: Gen [Cell Digit]
genCells = replicateM (size @Digit * size @Digit) genCell

mkGridOf :: [Cell Digit] -> Grid Digit
mkGridOf cs = def & grid .~ VU.fromList cs

{- | list the cells that aren't blank, for reporting counterexamples. showing the whole `Grid` hides too much: it leaves
any cell with five or more candidates empty.
-}
showCells :: [Cell Digit] -> String
showCells cs =
    unlines $
        [loc i <> ": " <> describe c | (i, c) <- zip [0 ..] cs, c /= mkCell] <> ["all other cells are blank"]
  where
    loc i = let (r, c) = i `quotRem` size @Digit in "r" <> show (r + 1) <> "c" <> show (c + 1)
    describe c = case c ^? _Known of
        Just d -> "known " <> show d
        Nothing -> "candidates " <> show (c ^.. _Possibly . _CellSet . BS.bsfolded)
