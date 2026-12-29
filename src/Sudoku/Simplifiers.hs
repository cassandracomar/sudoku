{-# LANGUAGE UndecidableInstances #-}

module Sudoku.Simplifiers where

import Control.Applicative (Alternative, (<|>))
import Control.Lens
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Reader.Class (MonadReader)
import Data.Functor (void)
import Data.Kind (Type)
import Data.List (intercalate)
import Data.Monoid (Sum)
import Data.Text.Lazy (Text)
import Data.Utils (Into)
import Data.Word (Word16)
import Sudoku.Cell
import Sudoku.Grid (
    Grid,
    SolverOptions,
    Tuple,
    dashRow,
    ensure,
    grid,
    printVerbose,
 )
import Sudoku.Summaries (
    AcrossRegion,
    ContradictionDesc,
    ExplainDesc (..),
    LocationAlignment,
    RegionSummaries,
    Summary,
    Union,
    ValueConstraint,
    appending,
    applySummary,
    checkSolved,
    countedPoss,
    digitLocations,
    explainHiddenSingles,
    explainKnowns,
    explainNakedSingles,
    explainSummary,
    filterSummariesByCount,
    imapRegionSummaries,
    knowns,
    mkHiddenSinglesUpd,
    possibilities,
    simplifyFromDigitsAligned,
    singlePossibility,
    summarizeWithContradictions,
    testForContradictions,
    updateFromHiddenSingles,
    updateFromKnowns,
    updateFromNakedSingles,
    valueAlignment,
 )
import Sudoku.Tuples (
    explainTuples,
    identifyCellTuples,
    identifyDigitTuples,
    setKnownTuples,
    updateFromTuples,
 )
import TextShow (Builder, TextShow (showb), toLazyText, unlinesB)

import Data.BitMap qualified as BM
import Data.HashSet qualified as HS
import Data.Map.Monoidal.Strict qualified as M
import Data.Text.Lazy.IO qualified as T
import Data.Vector qualified as MV
import Data.Vector qualified as V
import Data.Vector.Generic qualified as VG
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as MVU
import Data.Word16Set qualified as BS

data SimplifierResult s a
    = Contradicted
        { _simplifierOutput :: !(s a)
        , _contradictionDescs :: !(HS.HashSet (ContradictionDesc Int a))
        , _explanations :: [ExplainDesc a]
        }
    | Successful {_simplifierOutput :: !(s a), _explanations :: [ExplainDesc a], _isSolvedRes :: !Bool}

makeClassy ''SimplifierResult
makeClassyPrisms ''SimplifierResult

class HasGrid (s :: Type -> Type) where
    -- | get the underlying `grid` `VU.Vector` from the container type
    gridLens :: Lens' (s a) (VU.Vector (Cell a))

instance HasGrid Grid where
    gridLens = grid
    {-# INLINE gridLens #-}

class (VU.Unbox a, Enum a, Ord a, TextShow a, HasGrid s) => Simplifier f (s :: Type -> Type) a where
    -- | type family to determine the kind of `Monoid` we need for a particular simplifier
    type MonoidFor f a

    type MonoidFinalizedFor f a
    type MonoidFinalizedFor f a = MonoidFor f a

    type SummVec f :: Type -> Type

    type SummMVec f :: Type -> Type -> Type

    -- | apply the monoidal `RegionSummaries` to the `Grid`
    simplify :: f -> RegionSummaries (SummVec f) (MonoidFinalizedFor f a) -> s a -> s a

    -- | describe the updates the simplifier performed in this step
    explain :: (TextShow a) => f -> s a -> RegionSummaries (SummVec f) (MonoidFinalizedFor f a) -> [ExplainDesc a]

    -- | collect a monoidal summary for this step -- this summary will be collated into `RegionSummaries` and provided to `simplify`
    summarize :: f -> Fold (CellPos, Cell a) (AcrossRegion (Into (SummMVec f) (MonoidFor f a)))

    -- | friendly description of this simplifier's algorithm
    simplifierName :: f -> Builder

    -- | post-process the collected `RegionSummaries` -- can be used to filter summaries, e.g. to only keep those of a certain size.
    updateSummaries ::
        f -> s a -> RegionSummaries (SummVec f) (MonoidFor f a) -> RegionSummaries (SummVec f) (MonoidFinalizedFor f a)

data SimplifyKnowns = SimplifyKnowns deriving (Eq)

data SimplifyNakedSingles = SimplifyNakedSingles deriving (Eq)

data SimplifyHiddenSingles = SimplifyHiddenSingles deriving (Eq)

data SimplifyCellTuples = SimplifyCellTuples deriving (Eq)

data SimplifyDigitTuples = SimplifyDigitTuples deriving (Eq)

data SimplifyPointing = SimplifyPointing deriving (Eq)

type PrintConstraint f (s :: Type -> Type) a =
    (TextShow a, Eq a, TextShow (s a), Ord a, Enum a, Bounded a, VU.Unbox a, Eq (s a))

class (PrintConstraint f s a) => PrintStep f (s :: Type -> Type) a where
    getSimplifierName :: f -> Builder

    printStepImpl ::
        (MonadIO m, Alternative m, MonadReader SolverOptions m, Simplifier f s a) => f -> s a -> SimplifierResult s a -> m ()
    printStepImpl f g res = void (ensure (== g) g') <|> (printVerbose . toLazyText . unlinesB) step
      where
        stepHeader =
            [ dashRow
            , "Step: " <> getSimplifierName @_ @s @a f
            , "Starting Grid: "
            , showb g
            , "Actions: "
            ]
        stepFooter =
            [ ""
            , ""
            , "Resulting In: "
            , showb g'
            ]
        step = stepHeader <> fmap showb exps <> stepFooter
        exps = res ^. explanations
        g' = res ^. simplifierOutput

instance {-# OVERLAPPABLE #-} (PrintConstraint f s a, Simplifier f s a) => PrintStep f s a where
    getSimplifierName = simplifierName @f @s @a

instance {-# OVERLAPS #-} (PrintConstraint SimplifyKnowns s a, ValueConstraint a, HasGrid s) => PrintStep SimplifyKnowns s a where
    getSimplifierName = simplifierName @SimplifyKnowns @s @a
    printStepImpl _ _ _ = return ()

type SimplifierConstraint f (s :: Type -> Type) a =
    ( Simplifier f s a
    , Monoid (MonoidFor f a)
    , ValueConstraint a
    , HasGrid s
    , VG.Vector (SummVec f) (MonoidFor f a)
    , SummMVec f ~ VG.Mutable (SummVec f)
    )

{- | Existential wrapper holding a simplifier. provides type-directed dispatch to the execution function for a simplifier along with a token
  to allow dispatch to other functions that need to know the type of the currently executing simplifier.
-}
data Simplify (s :: Type -> Type) a where
    Simplify ::
        forall f s a.
        (SimplifierConstraint f s a, PrintStep f s a) =>
        { _simplifierHandle :: f
        {- ^ can't actually use this function as it leads to escape of the existential.
        provides a handle for dispatching simplifier-based effects. use via pattern-matching.
        -}
        , simplifier :: s a -> SimplifierResult s a
        -- ^ execution function for the wrapped simplifier
        }
        -> Simplify s a

mkSimplify :: (SimplifierConstraint f s a, PrintStep f s a) => f -> Simplify s a
mkSimplify = Simplify <*> fullSimplifyStep
{-# INLINE mkSimplify #-}

collectSummaries ::
    forall f (s :: Type -> Type) a.
    (SimplifierConstraint f s a) =>
    f -> s a -> Summary (SummVec f) (MonoidFor f a) a
collectSummaries f = summarizeWithContradictions @(SummMVec f) @(SummVec f) (gridLens . cells) (summarize @_ @s f)

fullSimplifyStep :: forall f s a. (SimplifierConstraint f s a) => f -> s a -> SimplifierResult s a
fullSimplifyStep f g
    | HS.null detectedContras = Successful g' exps isSolved
    | otherwise = Contradicted g' detectedContras exps
  where
    (!contras, !solvedSumms, !summs) = collectSummaries f g
    !isSolved = checkSolved solvedSumms
    !detectedContras = testForContradictions contras
    !summs' = updateSummaries f g summs
    -- shortcut calculating the new grid if the current grid is already solved
    !g' = if isSolved then g else simplify f summs' g
    exps = explain f g' summs'

instance (ValueConstraint a, HasGrid s) => Simplifier SimplifyKnowns s a where
    type MonoidFor SimplifyKnowns a = Union (CellSet a)
    type SummVec SimplifyKnowns = VU.Vector
    type SummMVec SimplifyKnowns = MVU.MVector

    updateSummaries _ _ = id
    {-# INLINE updateSummaries #-}
    simplify _ = applySummary id updateFromKnowns gridLens
    {-# INLINE simplify #-}
    explain _ _ = explainSummary explainKnowns
    {-# NOINLINE explain #-}
    summarize _ = knowns <. appending
    {-# INLINE summarize #-}
    simplifierName _ = "Remove Knowns from possible cell values"

instance (ValueConstraint a, HasGrid s) => Simplifier SimplifyNakedSingles s a where
    type MonoidFor SimplifyNakedSingles a = Union (CellSet a)
    type SummVec SimplifyNakedSingles = VU.Vector
    type SummMVec SimplifyNakedSingles = MVU.MVector

    updateSummaries _ _ = id
    {-# INLINE updateSummaries #-}
    simplify _ = applySummary id updateFromNakedSingles gridLens
    {-# INLINE simplify #-}
    explain _ _ = explainSummary explainNakedSingles
    {-# NOINLINE explain #-}
    summarize _ = singlePossibility <. appending
    {-# INLINE summarize #-}
    simplifierName _ = "(Naked Single) Set cells with just one option to Known"

instance (ValueConstraint a, HasGrid s) => Simplifier SimplifyHiddenSingles s a where
    type MonoidFor SimplifyHiddenSingles a = BM.BitMap a (Sum Word16)
    type SummVec SimplifyHiddenSingles = VU.Vector
    type SummMVec SimplifyHiddenSingles = MVU.MVector
    updateSummaries _ _ = filterSummariesByCount 1
    {-# INLINE updateSummaries #-}

    simplify _ = applySummary mkHiddenSinglesUpd updateFromHiddenSingles gridLens
    {-# INLINE simplify #-}
    explain _ _ = explainSummary explainHiddenSingles
    {-# NOINLINE explain #-}
    summarize _ = countedPoss <. appending
    {-# INLINE summarize #-}
    simplifierName _ = "(Hidden Single) Place digit with just one location"

instance (ValueConstraint a) => Simplifier SimplifyPointing Grid a where
    type MonoidFor SimplifyPointing a = LocationAlignment a
    type MonoidFinalizedFor SimplifyPointing a = LocationAlignment a
    type SummVec SimplifyPointing = V.Vector
    type SummMVec SimplifyPointing = MV.MVector
    updateSummaries _ _ = id
    {-# INLINE updateSummaries #-}
    simplify _ = simplifyFromDigitsAligned gridLens
    {-# INLINE simplify #-}
    explain _ _ _ = [LookedForPointing]
    summarize _ = valueAlignment <. appending
    {-# INLINE summarize #-}
    simplifierName _ = "(Pointing) Remove possibilities by locating alignment of values"

instance (ValueConstraint a) => Simplifier SimplifyCellTuples Grid a where
    type MonoidFor SimplifyCellTuples a = M.MonoidalMap a (BS.BitSet a)
    type MonoidFinalizedFor SimplifyCellTuples a = M.MonoidalMap RegionIndicator [Tuple a]
    type SummVec SimplifyCellTuples = V.Vector
    type SummMVec SimplifyCellTuples = MV.MVector
    updateSummaries _ _ = imapRegionSummaries identifyCellTuples
    {-# INLINE updateSummaries #-}
    simplify _ summs = setKnownTuples summs . applySummary id updateFromTuples gridLens summs
    {-# INLINE simplify #-}
    explain _ _ = explainSummary explainTuples
    {-# NOINLINE explain #-}
    summarize _ = possibilities <. appending
    {-# INLINE summarize #-}
    simplifierName _ = "Locate tuples based on possible values of cells"

instance (ValueConstraint a) => Simplifier SimplifyDigitTuples Grid a where
    type MonoidFor SimplifyDigitTuples a = M.MonoidalMap a (BS.BitSet a)
    type MonoidFinalizedFor SimplifyDigitTuples a = M.MonoidalMap RegionIndicator [Tuple a]
    type SummVec SimplifyDigitTuples = V.Vector
    type SummMVec SimplifyDigitTuples = MV.MVector
    updateSummaries _ _ = imapRegionSummaries identifyDigitTuples
    {-# INLINE updateSummaries #-}
    simplify _ summs = setKnownTuples summs . applySummary id updateFromTuples gridLens summs
    {-# INLINE simplify #-}
    explain _ _ = explainSummary explainTuples
    {-# NOINLINE explain #-}
    summarize _ = digitLocations <. appending
    {-# INLINE summarize #-}
    simplifierName _ = "Locate tuples based on possible locations of digits"

printUnquoted :: (MonadIO m) => Text -> m ()
printUnquoted = liftIO . T.putStrLn

cheapSimplifiers' :: (ValueConstraint a) => [[Simplify Grid a]]
cheapSimplifiers' =
    [ [mkSimplify SimplifyHiddenSingles]
    , [mkSimplify SimplifyNakedSingles]
    ]
{-# SPECIALIZE cheapSimplifiers' :: [[Simplify Grid Digit]] #-}

expensiveSimplifiers :: (ValueConstraint a) => [Simplify Grid a]
expensiveSimplifiers =
    [ mkSimplify SimplifyPointing
    , mkSimplify SimplifyCellTuples
    , mkSimplify SimplifyDigitTuples
    ]
{-# SPECIALIZE expensiveSimplifiers :: [Simplify Grid Digit] #-}

interleavedSteps :: (ValueConstraint a) => [Simplify Grid a]
interleavedSteps = [mkSimplify SimplifyKnowns]
{-# SPECIALIZE interleavedSteps :: [Simplify Grid Digit] #-}

orderSimplifiers :: (ValueConstraint a) => [[Simplify Grid a]] -> [Simplify Grid a]
orderSimplifiers = (interleavedSteps <>) . intercalate interleavedSteps
{-# SPECIALIZE orderSimplifiers :: [[Simplify Grid Digit]] -> [Simplify Grid Digit] #-}

cheapSimplifiers :: (ValueConstraint a) => [Simplify Grid a]
cheapSimplifiers = orderSimplifiers cheapSimplifiers'
{-# SPECIALIZE cheapSimplifiers :: [Simplify Grid Digit] #-}

-- | run the provided simplifier on the given `Grid`
runSimplifierPure :: (ValueConstraint a) => Simplify Grid a -> Grid a -> SimplifierResult Grid a
runSimplifierPure = simplifier
{-# SPECIALIZE runSimplifierPure :: Simplify Grid Digit -> Grid Digit -> SimplifierResult Grid Digit #-}
