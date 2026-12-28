{-# LANGUAGE Strict #-}
{-# LANGUAGE TemplateHaskell #-}

module Sudoku.Tuples where

import Control.Lens
import Control.Monad (guard)
import Data.Set.Lens (setOf)
import Data.Vector.Generic.Lens (vectorTraverse)
import Sudoku.Cell (
    Cell,
    CellPos,
    Digit (..),
    RegionIndicator (..),
    mkCell,
    mkKnown,
    _CellSet,
    _Possibly,
    _majorMinor,
 )
import Sudoku.Grid
import Sudoku.Summaries (
    ExplainDesc (TupleDesc),
    RegionSummaries,
    byRegion,
    enumerated,
    monoidalMapOf',
 )

import Data.Map.Monoidal.Strict qualified as M
import Data.Set qualified as S
import Data.Vector.Generic qualified as VG
import Data.Word16Set qualified as A.BS

-- Cell Tuples: a subset of cells in a region where their possible digits are restricted to a number of digits equal to the number of cells
--    (2, 5) in (r5c3, r5c4) is a 2/5 pair in row 5, so we can knock 2 and 5 out of possiblities for all other cells in the region
-- Digit Tuples: a subset of digits in a region where their possible locations are restricted to a number of cells equal to the number of digits
--    2 can occur only in r5c3 and r5c4 and 5 can only occur in r5c3 and r5c4 so we have a 2/5 pair in row 5 so we can knock all other digits out of contention for r5c3 and r5c4

-- with triples and higher, this gets more complicated:
--   a 2/3/4 triple marked as (2,3), (2,4), and (3, 4) in three cells is still a triple
--   if one digit can only occur in two of the cells but the other two digits in the triple can occur across three total cells, we still have a digit triple.

subsetN :: Int -> [a] -> [[a]]
subsetN 0 _ = []
subsetN m poss
    | m < 0 = []
    | length poss < m = []
    | otherwise = go m [([], poss)]
  where
    go :: Int -> [([a], [a])] -> [[a]]
    go 0 acc = map fst acc
    go t acc = go (t - 1) (concatMap expand acc)

    expand :: ([a], [a]) -> [([a], [a])]
    expand (prefix, xs) = [(x : prefix, rest) | (x, rest) <- tailsWithHead xs]

    tailsWithHead :: [a] -> [(a, [a])]
    tailsWithHead [] = []
    tailsWithHead (x : xs) = (x, xs) : tailsWithHead xs

ensureDisjoint ::
    ([(A.BS.BitSet a, A.BS.BitSet a)], A.BS.BitSet a)
    -> (A.BS.BitSet a, A.BS.BitSet a)
    -> ([(A.BS.BitSet a, A.BS.BitSet a)], A.BS.BitSet a)
ensureDisjoint (cts, remaining') (t, unioned)
    | all fullyDisjointed cts = ((t, unioned) : cts, remaining' A.BS.\\ unioned)
    | otherwise = (cts, remaining')
  where
    keysDisjoint = _1 %~ (`A.BS.disjoint` t)
    valuesDisjoint = _2 %~ (`A.BS.disjoint` unioned)
    fullyDisjointed = uncurry (&&) . valuesDisjoint . keysDisjoint

identifyTuples ::
    (Enum a, Bounded a, Ord a) =>
    Int -> A.BS.BitSet a -> M.MonoidalMap a (A.BS.BitSet a) -> ([(A.BS.BitSet a, A.BS.BitSet a)], A.BS.BitSet a)
identifyTuples n remaining valid
    | A.BS.size remaining < fromIntegral n = ([], remaining)
    | otherwise = foldl' ensureDisjoint ([], remaining) checkedTuples
  where
    checkedTuples = do
        t <- subsetN n (A.BS.toList remaining)
        let unioned = foldOf (folded . to (valid M.!?) . folded) t
        guard $ A.BS.size unioned == fromIntegral n
        pure (A.BS.fromList t, unioned)

identifyAllTuples ::
    forall a. (Enum a, Bounded a, Ord a) => M.MonoidalMap a (A.BS.BitSet a) -> [(A.BS.BitSet a, A.BS.BitSet a)]
identifyAllTuples valid = foldl' ensureDisjoint ([], allRemainingKeys) (prune $ go allRemainingKeys) & fst
  where
    allRemainingKeys = foldOf (ifolded . asIndex . to A.BS.singleton) valid
    tuplesOfSize (cts, remaining') n = identifyTuples n remaining' valid & _1 %~ (cts ++)
    maxTupleSize = fromEnum (maxBound @a)
    go remaining = foldl' tuplesOfSize ([], remaining) [2 .. maxTupleSize] & fst
    -- if we got a single tuple that's the size of the remaining slots to fill, it's kind of a useless tuple.
    prune checkedTuples
        | checkedTuples ^.. folded . _1 . to A.BS.size == [A.BS.size allRemainingKeys] = []
        | otherwise = checkedTuples

identifyCellTuples ::
    (Enum a, Bounded a, Ord a) =>
    RegionIndicator -> Int -> M.MonoidalMap a (A.BS.BitSet a) -> M.MonoidalMap RegionIndicator [Tuple a]
identifyCellTuples ri i = M.singleton ri . map toCellTuple . identifyAllTuples
  where
    toCellTuple (locs, digits) = Tuple ri i locs digits

identifyDigitTuples ::
    (Enum a, Bounded a, Ord a) =>
    RegionIndicator -> Int -> M.MonoidalMap a (A.BS.BitSet a) -> M.MonoidalMap RegionIndicator [Tuple a]
identifyDigitTuples ri i = M.singleton ri . map toDigitTuple . identifyAllTuples
  where
    toDigitTuple (digits, locs) = Tuple ri i locs digits

explainTuples :: RegionIndicator -> Int -> M.MonoidalMap RegionIndicator [Tuple a] -> [ExplainDesc a]
explainTuples ri _ summ = summ ^.. at ri . folded . folded . to tupleDesc
  where
    tupleDesc (Tuple ri' i locs digits) = TupleDesc ri' i locs digits

-- | convert a `CellPos` to its index within its region.
locIdx :: (Enum a) => CellPos -> RegionIndicator -> a
locIdx loc ri = (ri, loc) ^. _majorMinor . _3 . to (+ negate 1) . enumerated

-- | determine if a given `Cell` is contained within the provided `Tuple`
cellInTuple :: (Enum a, Bounded a) => CellPos -> Tuple a -> Bool
cellInTuple loc t = A.BS.member (locIdx loc (t ^. tupleRegion)) (t ^. tupleCells)

{- | update a `Cell` with all `Tuple`s discovered in that `Cell`'s regions.
if the `Cell` is contained within the `Tuple`, its possible values are restricted to those contained within the `Tuple`.
if the `Cell` is outside the `Tuple`, the values within the `Tuple` are removed from the `Cell`'s possible values.
-}
updateFromTuples ::
    forall a. (Enum a, Bounded a, Ord a) => M.MonoidalMap RegionIndicator [Tuple a] -> CellPos -> Cell a -> Cell a
updateFromTuples tuples loc c = foldlOf' (folded . folded) (flip applyTuple) c tuples
  where
    applyTuple t
        | cellInTuple loc t = _Possibly . _CellSet %~ A.BS.intersection (t ^. tupleDigits)
        | otherwise = _Possibly . _CellSet %~ (A.BS.\\ t ^. tupleDigits)

setKnownTuples ::
    forall v a.
    (Enum a, Bounded a, Ord a, VG.Vector v (M.MonoidalMap RegionIndicator [Tuple a])) =>
    RegionSummaries v (M.MonoidalMap RegionIndicator [Tuple a]) -> Grid a -> Grid a
setKnownTuples summs = knownTuples .~ (unionAcross Row `S.union` unionAcross Column `S.union` unionAcross Box)
  where
    unionAcross ri = setOf (ix ri . byRegion . vectorTraverse . folded . folded) summs

-- move to a test module...
testMapFold :: forall a. (Enum a, Bounded a, Ord a) => IndexedFold a [Cell a] (A.BS.BitSet a)
testMapFold = reindexed (toEnum @a) ifolded <. _Possibly . _CellSet

testRegionMap :: forall a. (Enum a, Bounded a, Ord a) => M.MonoidalMap a (A.BS.BitSet a)
testRegionMap = monoidalMapOf' testMapFold testCells
  where
    testVals = A.BS.fromList (take 2 [minBound @a ..])
    testKeys = take 2 . drop 2 $ fromEnum <$> [minBound @a ..]
    testCells = foldr (\k -> ix k . _Possibly . _CellSet .~ testVals) (take (fromEnum (maxBound @a) + 1) (repeat mkCell)) testKeys

testMostlySolved :: M.MonoidalMap Digit (A.BS.BitSet Digit)
testMostlySolved =
    monoidalMapOf' testMapFold $
        (mkKnown <$> [Six, Eight, Three, Five]) ++ [setPoss mkCell, setPoss mkCell] ++ (mkKnown <$> [One, Nine, Four])
  where
    setPoss = _Possibly . _CellSet .~ A.BS.fromList [Two, Seven]

testIdentifyTuples :: forall a. (Enum a, Bounded a, Ord a) => ([(A.BS.BitSet a, A.BS.BitSet a)], A.BS.BitSet a)
testIdentifyTuples = identifyTuples 2 (A.BS.fromList [minBound @a .. maxBound @a]) testRegionMap

testIdentifyAllTuples :: forall a. (Enum a, Bounded a, Ord a) => [(A.BS.BitSet a, A.BS.BitSet a)]
testIdentifyAllTuples = identifyAllTuples testRegionMap
