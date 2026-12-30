{- | strategy that locates digits within a region whose possible locations are entirely localized to an
intersecting region. when we find situations like this, we can remove that digit from all other unmarked
cells within that region, so long as the digit doesn't occur anywhere else in the intersecting region.
-}
module Sudoku.Pointing where

import Control.Lens
import Data.Foldable (fold)
import Foreign (unsafeShiftL)
import Sudoku.Cell (Cell, CellPos, RegionIndicator (..), locIdx, _CellSet, _Possibly, _majorMinor)
import Sudoku.Grid (Geometry, Grid, boxH, boxW, size)
import Sudoku.Summaries (ExplainDesc (..), LocationAlignment, RegionSummaries, completeDigitSet, imapRegionSummaries)

import Data.BitMap qualified as BM
import Data.Map qualified as Map
import Data.Vector.Unboxed qualified as VU
import Data.Word16Set qualified as BS

type Removals a = BM.BitMap a (BS.BitSet a) -- position in region -> digits to remove

-- a third of a row/column, or one row of a box
slice :: Int -> Int -> BS.BitSet a
slice n k = BS.BitSet (((1 `unsafeShiftL` n) - 1) `unsafeShiftL` (n * k)) -- k-th run of n positions
{-# INLINE slice #-}

boxColumn :: forall a. (Geometry a) => Int -> BS.BitSet a
boxColumn k = foldMap (\j -> BS.singleton (toEnum (j * (boxW @a) + k))) [0 .. (boxH @a) - 1]
{-# INLINE boxColumn #-}

-- | digits whose remaining locations all fall within the given positions
confinedTo :: (BM.Bucketed a a) => BS.BitSet a -> LocationAlignment a -> BS.BitSet a
confinedTo ps = BM.ifoldl' (\d acc ls -> if BS.null (ls BS.\\ ps) then BS.insert d acc else acc) BS.empty
{-# INLINE confinedTo #-}

-- | union of `f` over the two indices other than our own; `f` runs once per index
fromOthers :: Int -> (Int -> BS.BitSet a) -> Int -> BS.BitSet a
fromOthers n f = \own -> VU.ifoldl' (\acc k x -> if k == own then acc else acc <> x) BS.empty xs
  where
    xs = VU.generate n f
{-# INLINE fromOthers #-}

pointingRemovals ::
    forall a.
    (Geometry a) =>
    RegionSummaries VU.Vector (LocationAlignment a) -> RegionSummaries VU.Vector (Removals a)
pointingRemovals summs = imapRegionSummaries (\ri i _ -> build (target ri (i - 1))) summs
  where
    h = boxH @a
    w = boxW @a
    region :: RegionIndicator -> Int -> LocationAlignment a
    region ri n = summs ^. ix ri . ix (fromIntegral n + 1)

    build f = BM.fromList [(toEnum p, ds) | p <- [0 .. size @a - 1], let ds = f p, not (BS.null ds)]

    target Row r = fromOthers h (\k -> confinedTo (slice w (r `rem` h)) (region Box ((r `quot` h) * h + k))) . (`quot` w)
    target Column c = fromOthers w (\k -> confinedTo (boxColumn (c `rem` w)) (region Box (k * h + c `quot` w))) . (`quot` h)
    target Box b = \p -> byRow (p `quot` w) <> byCol (p `rem` w)
      where
        (band, stack) = b `quotRem` h
        byRow = fromOthers h \k -> confinedTo (slice w stack) (region Row (band * h + k))
        byCol = fromOthers w \k -> confinedTo (slice h band) (region Column (stack * w + k))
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
    forall a. (Geometry a, Ord a) => Grid a -> RegionIndicator -> Int -> Removals a -> [ExplainDesc a]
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
            | otherwise ->
                [(Row, fromIntegral r) | fits (slice (boxW @a) (fromIntegral r `rem` (boxH @a)))]
                    <> [(Column, fromIntegral c) | fits (boxColumn ((fromIntegral c - 1) `rem` (boxW @a)))]
          where
            (r, c, b) = cellAt p
            fits line = BS.null (kept BS.\\ line)
{-# INLINE explainPointing #-}
