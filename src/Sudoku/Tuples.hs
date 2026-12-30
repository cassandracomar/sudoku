{-# LANGUAGE Strict #-}
{-# LANGUAGE TemplateHaskell #-}

module Sudoku.Tuples where

import Control.Lens
import Data.Set.Lens (setOf)
import Data.Vector.Generic.Lens (vectorTraverse)
import Sudoku.Cell (
    Cell,
    CellPos,
    Digit (..),
    RegionIndicator (..),
    locIdx,
    mkCell,
    mkKnown,
    _CellSet,
    _Possibly,
    _majorMinor,
 )
import Sudoku.Grid (
    Grid,
    Tuple (Tuple),
    knownTuples,
    tupleCells,
    tupleRegion,
 )
import Sudoku.Summaries (
    ExplainDesc (TupleDesc),
    RegionSummaries,
    byRegion,
 )

import Data.BitMap qualified as BM
import Data.Map qualified as Map
import Data.Set qualified as S
import Data.Vector.Generic qualified as VG
import Data.Word16Set qualified as BS

type RegionTuples a = BM.BitMap a (BS.BitSet a)

type FinalTuples a = (BS.BitSet a, RegionTuples a) -- all digits used by tuples, and the tuples

regionTuples :: (BM.Bucketed a a) => RegionIndicator -> Int -> RegionTuples a -> [Tuple a]
regionTuples ri i m =
    [ Tuple ri i cells' ds
    | (ds, cells') <- Map.toList (Map.fromListWith BS.union [(ds, BS.singleton c) | (c, ds) <- BM.toList m])
    ]

withUsed :: (BM.Bucketed a a) => RegionTuples a -> FinalTuples a
withUsed m = (BM.foldl' BS.union BS.empty m, m)
{-# INLINE withUsed #-}

-- Cell Tuples: a subset of cells in a region where their possible digits are restricted to a number of digits equal to the number of cells
--    (2, 5) in (r5c3, r5c4) is a 2/5 pair in row 5, so we can knock 2 and 5 out of possiblities for all other cells in the region
-- Digit Tuples: a subset of digits in a region where their possible locations are restricted to a number of cells equal to the number of digits
--    2 can occur only in r5c3 and r5c4 and 5 can only occur in r5c3 and r5c4 so we have a 2/5 pair in row 5 so we can knock all other digits out of contention for r5c3 and r5c4

-- with triples and higher, this gets more complicated:
--   a 2/3/4 triple marked as (2,3), (2,4), and (3, 4) in three cells is still a triple
--   if one digit can only occur in two of the cells but the other two digits in the triple can occur across three total cells, we still have a digit triple.

ensureDisjoint ::
    ([(BS.BitSet a, BS.BitSet a)], BS.BitSet a)
    -> (BS.BitSet a, BS.BitSet a)
    -> ([(BS.BitSet a, BS.BitSet a)], BS.BitSet a)
ensureDisjoint (cts, remaining') (t, unioned)
    | all fullyDisjointed cts = ((t, unioned) : cts, remaining' BS.\\ t)
    | otherwise = (cts, remaining')
  where
    keysDisjoint = _1 %~ (`BS.disjoint` t)
    valuesDisjoint = _2 %~ (`BS.disjoint` unioned)
    fullyDisjointed = uncurry (&&) . valuesDisjoint . keysDisjoint

identifyTuples ::
    forall a.
    (BM.Bucketed a a) =>
    Word -> BS.BitSet a -> BM.BitMap a (BS.BitSet a) -> ([(BS.BitSet a, BS.BitSet a)], BS.BitSet a)
identifyTuples sz remaining valid = go sz remaining BS.empty BS.empty ([], remaining)
  where
    -- t: keys picked so far, u: union of their values
    go !need !rest !t !u !acc
        | need == 0 = if BS.size u == sz then ensureDisjoint acc (t, u) else acc
        | BS.size rest < need = acc
        | otherwise = case BS.first rest of
            Nothing -> acc
            Just k -> go need rest' t u withK -- then try without k
              where
                rest' = BS.delete k rest
                u' = u `BS.union` (valid BM.! k)
                withK -- first try with k
                    | BS.size u' > sz = acc
                    | otherwise = go (need - 1) rest' (BS.insert k t) u' acc

identifyAllTuples ::
    forall a.
    (Enum a, Bounded a, BM.Bucketed a a) => RegionTuples a -> [(BS.BitSet a, BS.BitSet a)]
identifyAllTuples valid = foldl' ensureDisjoint ([], allRemainingKeys) (prune $ go allRemainingKeys) & fst
  where
    allRemainingKeys = foldlOf' (BM.bitMapping . asIndex) (flip BS.insert) BS.empty valid
    tuplesOfSize (cts, remaining') n = identifyTuples n remaining' valid & _1 %~ (cts ++)
    maxTupleSize = fromIntegral $ (fromEnum (maxBound @a)) `div` 2
    go remaining = foldl' tuplesOfSize ([], remaining) [2 .. maxTupleSize] & fst
    -- if we got a single tuple that's the size of the remaining slots to fill, it's kind of a useless tuple.
    prune checkedTuples
        | checkedTuples ^.. folded . _1 . to BS.size == [BS.size allRemainingKeys] = []
        | otherwise = checkedTuples

identifyCellTuples :: (BM.Bucketed a a) => BM.BitMap a (BS.BitSet a) -> RegionTuples a
identifyCellTuples valid = BM.fromList [(c, ds) | (cells', ds) <- identifyAllTuples valid, c <- BS.toList cells']

identifyDigitTuples :: (BM.Bucketed a a) => RegionTuples a -> RegionTuples a
identifyDigitTuples valid = BM.fromList [(c, ds) | (ds, cells') <- identifyAllTuples valid, c <- BS.toList cells']

explainTuples :: (BM.Bucketed a a) => RegionIndicator -> Int -> FinalTuples a -> [ExplainDesc a]
explainTuples ri i (_, m) = [TupleDesc ri (i + 1) cells' ds | Tuple _ _ cells' ds <- regionTuples ri (i + 1) m]

-- | determine if a given `Cell` is contained within the provided `Tuple`
cellInTuple :: (Enum a, Bounded a) => CellPos -> Tuple a -> Bool
cellInTuple loc t = BS.member (locIdx loc (t ^. tupleRegion)) (t ^. tupleCells)

{- | update a `Cell` with all `Tuple`s discovered in that `Cell`'s regions.
if the `Cell` is contained within the `Tuple`, its possible values are restricted to those contained within the `Tuple`.
if the `Cell` is outside the `Tuple`, the values within the `Tuple` are removed from the `Cell`'s possible values.
-}
updateFromTuples ::
    forall v a.
    (BM.Bucketed a a, VG.Vector v (FinalTuples a)) =>
    RegionSummaries v (FinalTuples a) -> CellPos -> Cell a -> Cell a
updateFromTuples summs loc = _Possibly . _CellSet %~ restrict Row . restrict Column . restrict Box
  where
    restrict ri ds = case BM.lookup (locIdx loc ri) m of
        Just o -> ds `BS.intersection` o
        Nothing -> ds BS.\\ used
      where
        major = (ri, loc) ^. _majorMinor . _2
        (used, m) = summs ^. ix ri . ix (fromIntegral major)

setKnownTuples ::
    forall v a.
    (BM.Bucketed a a, VG.Vector v (FinalTuples a)) => RegionSummaries v (FinalTuples a) -> Grid a -> Grid a
setKnownTuples summs = knownTuples .~ (unionAcross Row `S.union` unionAcross Column `S.union` unionAcross Box)
  where
    toRegionTuples ri (i, (_, m)) = regionTuples ri i m
    sel ri = ix ri . byRegion . reindexed (+ 1) vectorTraverse . withIndex . to (toRegionTuples ri) . folded
    unionAcross ri = setOf (sel ri) summs

-- move to a test module...
testMapFold :: forall a. (Enum a, Bounded a) => IndexedFold a [Cell a] (BS.BitSet a)
testMapFold = reindexed (toEnum @a) ifolded <. _Possibly . _CellSet

testRegionMap :: forall a. (Enum a, Bounded a, BM.Bucketed a a) => RegionTuples a
testRegionMap = BM.bitMapOf testMapFold testCells
  where
    testVals = BS.fromList (take 2 [minBound @a ..])
    testKeys = take 2 . drop 2 $ fromEnum <$> [minBound @a ..]
    testCells = foldr (\k -> ix k . _Possibly . _CellSet .~ testVals) (take (fromEnum (maxBound @a) + 1) (repeat mkCell)) testKeys

testMostlySolved :: RegionTuples Digit
testMostlySolved =
    BM.bitMapOf testMapFold $
        (mkKnown <$> [Six, Eight, Three, Five]) ++ [setPoss mkCell, setPoss mkCell] ++ (mkKnown <$> [One, Nine, Four])
  where
    setPoss = _Possibly . _CellSet .~ BS.fromList [Two, Seven]

testIdentifyTuples ::
    forall a. (Enum a, Bounded a, BM.Bucketed a a) => ([(BS.BitSet a, BS.BitSet a)], BS.BitSet a)
testIdentifyTuples = identifyTuples 2 (BS.fromList [minBound @a .. maxBound @a]) testRegionMap

testIdentifyAllTuples ::
    forall a. (Enum a, Bounded a, BM.Bucketed a a) => [(BS.BitSet a, BS.BitSet a)]
testIdentifyAllTuples = identifyAllTuples testRegionMap
