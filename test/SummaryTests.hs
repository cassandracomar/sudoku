{- | check the region summaries against a model: gather each region's cells into a list, then compute the answer from
that list in the most obvious way. the model shares no code with the folds or their indexing, so it applies equally
to any other way of computing the same summaries.
-}
module SummaryTests (summaryTests) where

import Control.Lens
import Data.Foldable (for_)
import Data.Maybe (mapMaybe)
import Data.String (IsString (fromString))
import Generators (genCells, mkGridOf, showCells)
import Sudoku.Cell (Cell, CellSet (CellSet), Digit, RegionIndicator (..), _CellSet, _Known, _Possibly)
import Sudoku.Grid (Grid, boxH, boxW, size)
import Sudoku.Simplifiers (
    SimplifyCellTuples (SimplifyCellTuples),
    SimplifyDigitTuples (SimplifyDigitTuples),
    SimplifyHiddenSingles (SimplifyHiddenSingles),
    SimplifyKnowns (SimplifyKnowns),
    SimplifyNakedSingles (SimplifyNakedSingles),
    SimplifyPointing (SimplifyPointing),
    collectSummaries,
 )
import Sudoku.Summaries (Contradictions (..), RegionSummaries, Seen (..), Union (Union), byRegion)
import Test.Falsify (Property, assert, genWith, (.$))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import Data.BitMap qualified as BM
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Data.Word16Set qualified as BS
import Test.Falsify.Predicate qualified as P

summaryTests :: TestTree
summaryTests =
    testGroup
        "Region summaries match the model"
        [ matches "contradictions" (fst . collectSummaries SimplifyKnowns) viewContradictions $ \cs ->
            ( [p | (p, Just []) <- zip [0 ..] (map candidates cs)]
            , atLeast 1 (possible cs)
            , atLeast 1 (known cs)
            , atLeast 2 (known cs)
            )
        , matches "known digits" (snd . collectSummaries SimplifyKnowns) viewUnion (atLeast 1 . known)
        , matches "naked singles" (snd . collectSummaries SimplifyNakedSingles) viewUnion $ \cs ->
            atLeast 1 [d | Just [d] <- map candidates cs]
        , matches "hidden singles" (snd . collectSummaries SimplifyHiddenSingles) viewSeen $ \cs ->
            (atLeast 1 (possible cs), atLeast 2 (possible cs))
        , matches "pointing" (snd . collectSummaries SimplifyPointing) viewMap digitPositions
        , matches "digit tuples" (snd . collectSummaries SimplifyDigitTuples) viewMap digitPositions
        , matches "cell tuples" (snd . collectSummaries SimplifyCellTuples) viewMap $ \cs ->
            [(p, map fromEnum ds) | (p, Just ds) <- zip [0 ..] (map candidates cs)]
        ]

{- | compare a summary with its model on random grids. both sides are converted to plain lists first, which keeps the
model simple and makes failures readable.
-}
matches ::
    (VU.Unbox m, Eq view, Show view) =>
    String
    -> (Grid Digit -> RegionSummaries VU.Vector m)
    -> (m -> view)
    -> ([Cell Digit] -> view)
    -> TestTree
matches name summarize view' model = testProperty name prop
  where
    prop :: Property ()
    prop = do
        cs <- genWith (Just . showCells) genCells
        let summs = summarize (mkGridOf cs)
        for_ ((,) <$> [Row, Column, Box] <*> [0 .. size @Digit - 1]) $ \(ri, i) ->
            let name' = fromString (show ri <> " " <> show (i + 1))
                actual = view' ((summs ^. ix ri . byRegion) VU.! i)
            in assert $ P.expect (model (regionCells cs ri i)) .$ (name', actual)

-- | a region's cells, ordered by their position within it. regions and positions are both 0-based.
regionCells :: [Cell Digit] -> RegionIndicator -> Int -> [Cell Digit]
regionCells cs ri i = [grid' V.! (r * n + c) | (r, c) <- map loc [0 .. n - 1]]
  where
    grid' = V.fromList cs
    n = size @Digit
    h = boxH @Digit
    w = boxW @Digit
    loc p = case ri of
        Row -> (i, p)
        Column -> (p, i)
        Box -> ((i `quot` h) * h + p `quot` w, (i `rem` h) * w + p `rem` w)

-- | `Nothing` for cells that are already known
candidates :: Cell Digit -> Maybe [Digit]
candidates = fmap BS.toList . preview (_Possibly . _CellSet)

known, possible :: [Cell Digit] -> [Digit]
known = mapMaybe (preview _Known)
possible = concat . mapMaybe candidates

-- | digits that occur at least this many times
atLeast :: Int -> [Digit] -> [Digit]
atLeast n ds = [d | d <- [minBound .. maxBound], length (filter (== d) ds) >= n]

-- | each digit that's still a candidate somewhere, with the positions it can go in
digitPositions :: [Cell Digit] -> [(Int, [Int])]
digitPositions cs =
    [ (fromEnum d, ps)
    | d <- [minBound .. maxBound]
    , let ps = [p | (p, Just ds) <- zip [0 ..] (map candidates cs), d `elem` ds]
    , not (null ps)
    ]

viewUnion :: Union (CellSet Digit) -> [Digit]
viewUnion (Union (CellSet ds)) = BS.toList ds

viewSeen :: Seen Digit -> ([Digit], [Digit])
viewSeen (Seen once twice) = (BS.toList once, BS.toList twice)

-- | `_emptyLocs` holds 1-based positions
viewContradictions :: Contradictions Digit -> ([Int], [Digit], [Digit], [Digit])
viewContradictions (Contradictions (Union (CellSet empties)) poss (Seen once twice)) =
    (map (subtract 1 . fromIntegral) (BS.toList empties), BS.toList poss, BS.toList once, BS.toList twice)

-- | these maps use `Digit` for positions as well as digits, so show both as plain indices
viewMap :: BM.BitMap Digit (BS.BitSet Digit) -> [(Int, [Int])]
viewMap m = [(fromEnum k, map fromEnum (BS.toList v)) | (k, v) <- BM.toList m]
