{- | strategy that locates digits within a region whose possible locations are entirely localized to an
intersecting region. when we find situations like this, we can remove that digit from all other unmarked
cells within that region, so long as the digit doesn't occur anywhere else in the intersecting region.
-}
module Sudoku.Pointing where

import Control.Lens
import Data.Foldable (fold)
import Foreign (unsafeShiftL)
import Sudoku.Cell (Cell, CellPos, RegionIndicator (..), locIdx, _CellSet, _Possibly, _majorMinor)
import Sudoku.Grid (Grid)
import Sudoku.Summaries (ExplainDesc (..), LocationAlignment, RegionSummaries, completeDigitSet, imapRegionSummaries)

import Data.BitMap qualified as BM
import Data.Map qualified as Map
import Data.Vector.Unboxed qualified as VU
import Data.Word16Set qualified as BS

type Removals a = BM.BitMap a (BS.BitSet a) -- position in region -> digits to remove

-- a third of a row/column, or one row of a box
third :: Int -> BS.BitSet a
third k = BS.BitSet (0x7 `unsafeShiftL` (3 * k))
{-# INLINE third #-}

boxColumn :: Int -> BS.BitSet a
boxColumn k = BS.BitSet (0x49 `unsafeShiftL` k) -- positions k, k+3, k+6
{-# INLINE boxColumn #-}

-- | digits whose remaining locations all fall within the given positions
confinedTo :: (BM.Bucketed a a) => BS.BitSet a -> LocationAlignment a -> BS.BitSet a
confinedTo ps = BM.ifoldl' (\d acc ls -> if BS.null (ls BS.\\ ps) then BS.insert d acc else acc) BS.empty
{-# INLINE confinedTo #-}

-- | union of `f` over the two indices other than our own; `f` runs once per index
fromOthers :: (Int -> BS.BitSet a) -> Int -> BS.BitSet a
fromOthers f = \case
    0 -> y <> z
    1 -> x <> z
    _ -> x <> y
  where
    x = f 0
    y = f 1
    z = f 2
{-# INLINE fromOthers #-}

pointingRemovals ::
    forall a.
    (BM.Bucketed a a) =>
    RegionSummaries VU.Vector (LocationAlignment a) -> RegionSummaries VU.Vector (Removals a)
pointingRemovals summs = imapRegionSummaries (\ri i _ -> build (target ri (i - 1))) summs
  where
    region :: RegionIndicator -> Int -> LocationAlignment a
    region ri n = summs ^. ix ri . ix (fromIntegral n + 1)

    build f = BM.fromList [(toEnum p, ds) | p <- [0 .. 8], let ds = f p, not (BS.null ds)]

    target :: RegionIndicator -> Int -> Int -> BS.BitSet a
    target Row r = \p -> outs (p `quot` 3)
      where
        outs = fromOthers \k -> confinedTo (third (r `rem` 3)) (region Box ((r `quot` 3) * 3 + k))
    target Column c = \p -> outs (p `quot` 3)
      where
        outs = fromOthers \k -> confinedTo (boxColumn (c `rem` 3)) (region Box (k * 3 + c `quot` 3))
    target Box b = \p -> byRow (p `quot` 3) <> byCol (p `rem` 3)
      where
        (band, stack) = b `quotRem` 3
        byRow = fromOthers \k -> confinedTo (third stack) (region Row (band * 3 + k))
        byCol = fromOthers \k -> confinedTo (third band) (region Column (stack * 3 + k))
{-# INLINE pointingRemovals #-}

updateFromPointing ::
    (BM.Bucketed a a) => RegionSummaries VU.Vector (Removals a) -> CellPos -> Cell a -> Cell a
updateFromPointing summs loc = _Possibly . _CellSet %~ (BS.\\ (from' Row <> from' Column <> from' Box))
  where
    from' ri = fold (BM.lookup (locIdx loc ri) (summs ^. ix ri . ix (fromIntegral major)))
      where
        major = (ri, loc) ^. _majorMinor . _2
{-# INLINE updateFromPointing #-}

explainPointing ::
    forall a. (BM.Bucketed a a, Ord a) => Grid a -> RegionIndicator -> Int -> Removals a -> [ExplainDesc a]
explainPointing g ri i m =
    [ PointingDesc d (sources (completeDigitSet BS.\\ ps)) ri (i + 1) changed
    | (d, ps) <- Map.toList byDigit
    , let changed = [loc | p <- BS.toList ps, let loc = cellAt p, isCandidate d loc]
    , not (null changed)
    ]
  where
    byDigit = Map.fromListWith (<>) [(d, BS.singleton p) | (p, ds) <- BM.toList m, d <- BS.toList ds]

    cellAt :: a -> CellPos
    cellAt p = (ri, i + 1, fromEnum p + 1) ^. re _majorMinor . _2

    isCandidate d loc = maybe False (BS.member d) (g ^? ix loc . _Possibly . _CellSet)

    sources kept = case BS.first kept of
        Nothing -> [] -- pushed out from two sides: the grid is contradicted
        Just p
            | ri /= Box -> [(Box, fromIntegral b)]
            | otherwise -> [(Row, fromIntegral r) | fits third] <> [(Column, fromIntegral c) | fits boxColumn]
          where
            (r, c, b) = cellAt p
            fits line = any (\k -> BS.null (kept BS.\\ line k)) [0 .. 2]
{-# INLINE explainPointing #-}
