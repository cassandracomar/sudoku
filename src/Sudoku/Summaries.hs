{-# LANGUAGE Strict #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- | this module provides monoidal summaries of a grid. these summaries provide the workhorses we use to actually define simplifier rules
and are therefore the basic building blocks of the solver. the idea is to only process the grid twice per step. we'd love to do once per step
but applying the updates can't happen at the same time as info collection because we need non-local information when determining what update
to apply to each cell -- i.e. a summary of each cell's `Row`, `Column`, and `Box`. so we instead collect summaries monoidally, appending
a single cell's summary to the summaries for each of its `Row`/`Column`/`Box`.
-}
module Sudoku.Summaries where

import Control.Applicative ((<**>))
import Control.DeepSeq (NFData)
import Control.Lens
import Control.Lens.Extras (is)
import Control.Monad.ST (ST, runST)
import Data.Containers.ListUtils (nubOrd)
import Data.Default (Default (def))
import Data.Functor (($>))
import Data.Hashable (Hashable)
import Data.List (sort)
import Data.Monoid (Sum (..))
import Data.Utils (Into (..), append, (>>>>))
import Data.Vector.Generic.Lens (vectorIx, vectorTraverse)
import Data.Vector.Unboxed (IsoUnbox, MVector (MV_3))
import Data.Word (Word16, Word8)
import Data.Word16Set (bsfolded)
import GHC.Base (inline)
import GHC.Exts (coerce)
import GHC.Generics (Generic)
import GHC.TypeLits (Nat, natVal)
import GHC.TypeLits.Singletons (KnownNat)
import Language.Haskell.TH.Syntax (Lift (..))
import Sudoku.Cell
import Sudoku.Grid (
    Grid,
    allIndicesV,
    allSame,
    boxAt,
    colAt,
    ensure,
    removePossibilitiesOfOn,
    rowAt,
    sameBox,
    sameCol,
    sameRow,
    (@\\),
 )
import TextShow (TextShow (showb), toString)
import TextShow.Data.List (showbListWith)

import Data.BitMap qualified as BM
import Data.Foldable qualified as F
import Data.HashSet qualified as HS
import Data.IntMap.Internal qualified as MM
import Data.IntMap.Monoidal.Strict qualified as M
import Data.IntMap.Strict qualified as MS
import Data.Map.Monoidal.Strict qualified as MMS
import Data.Vector qualified as V
import Data.Vector.Generic qualified as VG
import Data.Vector.Generic.Mutable qualified as MVG
import Data.Vector.Primitive qualified as VP
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Base qualified as MVU
import Data.Word16Set qualified as A.BS

-- | `A.BS.BitSet` with all digits marked
completeDigitSet :: forall a. (Enum a, Bounded a) => A.BS.BitSet a
completeDigitSet = F.foldl' (flip A.BS.insert) A.BS.empty [minBound @a .. maxBound @a]
{-# INLINE [47] completeDigitSet #-}

{-# RULES
"completeDigitSet/Digit"
    completeDigitSet @Digit =
        $(lift (F.foldl' (flip A.BS.insert) A.BS.empty [minBound .. maxBound @Digit]))
    #-}

newtype Union a = Union {runUnion :: a}
    deriving (Eq, Ord, Generic)

instance IsoUnbox (Union (CellSet a)) Word16 where
    fromURepr = Union . CellSet . A.BS.BitSet
    toURepr (Union (CellSet (A.BS.BitSet bs))) = bs

newtype instance VU.MVector s (Union a) = MV_Union (VU.MVector s Word16)

newtype instance VU.Vector (Union a) = V_Union (VU.Vector Word16)

deriving via (Union (CellSet a) `VU.As` Word16) instance MVG.MVector MVU.MVector (Union (CellSet a))

deriving via (Union (CellSet a) `VU.As` Word16) instance VG.Vector VU.Vector (Union (CellSet a))

instance VU.Unbox (Union (CellSet a))

makePrisms ''Union

newtype Intersects a = Intersects {runIntersection :: a} deriving (Eq, Ord, VP.Prim, Generic)

instance IsoUnbox (Intersects (CellSet a)) Word16 where
    fromURepr = Intersects . CellSet . A.BS.BitSet
    toURepr (Intersects (CellSet (A.BS.BitSet bs))) = bs

newtype instance VU.MVector s (Intersects a) = MV_Intersects (VU.MVector s Word16)

newtype instance VU.Vector (Intersects a) = V_Intersects (VU.Vector Word16)

deriving via (Intersects (CellSet a) `VU.As` Word16) instance MVG.MVector MVU.MVector (Intersects (CellSet a))

deriving via (Intersects (CellSet a) `VU.As` Word16) instance VG.Vector VU.Vector (Intersects (CellSet a))

makePrisms ''Intersects

class SetLike a where
    union :: a -> a -> a
    setEmpty :: a
    intersection :: a -> a -> a
    setFull :: a

instance (Enum a, Bounded a) => SetLike (CellSet a) where
    !x `union` !y = coerce $! _bitSet x `A.BS.union` _bitSet y
    {-# INLINE union #-}
    setEmpty = coerce A.BS.empty
    {-# INLINE setEmpty #-}
    !x `intersection` !y = coerce $! _bitSet x `A.BS.intersection` _bitSet y
    {-# INLINE intersection #-}
    setFull = coerce (completeDigitSet @a)
    {-# INLINE setFull #-}

instance (SetLike a) => Semigroup (Union a) where
    Union !x <> Union !y = coerce $! x `union` y
    {-# INLINE (<>) #-}

instance (SetLike a) => Semigroup (Intersects a) where
    Intersects !x <> Intersects !y = coerce $! x `intersection` y
    {-# INLINE (<>) #-}

instance (SetLike a) => Monoid (Union a) where
    mempty = coerce (setEmpty @a)
    {-# INLINE mempty #-}

instance (SetLike a) => Monoid (Intersects a) where
    mempty = coerce (setFull @a)
    {-# INLINE mempty #-}

data NoMoreThan (n :: Nat) a where
    NoMoreThan :: {-# UNPACK #-} !Word8 -> NoMoreThan n a
    TooMany :: NoMoreThan n a

type role NoMoreThan phantom phantom

nmtMax :: forall (n :: Nat). (KnownNat n) => Word8
nmtMax = fromIntegral (natVal @n undefined)

deriving instance Generic (NoMoreThan n a)

deriving instance Eq (NoMoreThan n a)

deriving instance Ord (NoMoreThan n a)

instance (KnownNat n) => Semigroup (NoMoreThan (n :: Nat) a) where
    TooMany <> _ = TooMany
    _ <> TooMany = TooMany
    (NoMoreThan x) <> (NoMoreThan y)
        | x + y <= nmtMax @n = NoMoreThan (x + y)
        | otherwise = TooMany
    {-# INLINE (<>) #-}

instance (KnownNat n) => Monoid (NoMoreThan (n :: Nat) a) where
    mempty = NoMoreThan 0
    {-# INLINE mempty #-}

makePrisms ''NoMoreThan

singleOccurrence :: IndexedFold a a (NoMoreThan n a)
singleOccurrence = ifolding (Identity . (,NoMoreThan 1))
{-# INLINE singleOccurrence #-}

occurrenceCounting ::
    forall a. (VU.IsoUnbox a Word16, Enum a) => IndexedFold CellPos (CellPos, Cell a) (M.MonoidalIntMap (NoMoreThan 1 a))
occurrenceCounting = ifolding (Identity . over _2 (ifoldlOf' ks (flip . M.insert . fromEnum) M.empty))
  where
    ks = _Known . singleOccurrence
{-# INLINE occurrenceCounting #-}

data OccursExactly (n :: Nat) a where
    OccursTooFew :: {-# UNPACK #-} !Word8 -> OccursExactly n a
    Exactly :: {-# UNPACK #-} !Word8 -> OccursExactly n a
    OccursTooMany :: OccursExactly n a

type role OccursExactly phantom phantom

deriving instance Generic (OccursExactly n a)

deriving instance Eq (OccursExactly n a)

deriving instance Ord (OccursExactly n a)

deriving instance Show (OccursExactly n a)

instance (KnownNat n) => Semigroup (OccursExactly (n :: Nat) a) where
    OccursTooMany <> _ = OccursTooMany
    _ <> OccursTooMany = OccursTooMany
    Exactly k <> Exactly k'
        | k + k' < nmtMax @n = OccursTooFew (k + k')
        | k + k' == nmtMax @n = Exactly (k + k')
        | otherwise = OccursTooMany
    Exactly k <> OccursTooFew k'
        | k + k' < nmtMax @n = OccursTooFew (k + k')
        | k + k' == nmtMax @n = Exactly (k + k')
        | otherwise = OccursTooMany
    OccursTooFew k <> Exactly k'
        | k + k' < nmtMax @n = OccursTooFew (k + k')
        | k + k' == nmtMax @n = Exactly (k + k')
        | otherwise = OccursTooMany
    OccursTooFew k <> OccursTooFew k'
        | k + k' < nmtMax @n = OccursTooFew (k + k')
        | k + k' == nmtMax @n = Exactly (k + k')
        | otherwise = OccursTooMany
    {-# INLINE (<>) #-}

instance (KnownNat n) => Monoid (OccursExactly (n :: Nat) a) where
    -- force the right constructor to be applied
    mempty = OccursTooFew 0 <> OccursTooFew 0
    {-# INLINE mempty #-}

makePrisms ''OccursExactly

occursTooFew :: (KnownNat n) => IndexedFold a a (OccursExactly n a)
-- force the right constructor to be applied
occursTooFew = ifolding (Identity . (,OccursTooFew 1 <> OccursTooFew 0))
{-# INLINE occursTooFew #-}

possibilityCounting ::
    (VU.IsoUnbox a Word16, Enum a, Bounded a) =>
    IndexedFold CellPos (CellPos, Cell a) (M.MonoidalIntMap (OccursExactly 1 a))
possibilityCounting = ifolding (Identity . over _2 (ifoldlOf' poss (flip . M.insert . fromEnum) M.empty))
  where
    poss = _Possibly . _CellSet . bsfolded . occursTooFew
{-# INLINE possibilityCounting #-}

newtype LocationAlignment a = LocationAlignment {locations :: M.MonoidalIntMap (V.Vector CellPos)}

deriving via (M.MonoidalIntMap (V.Vector CellPos)) instance (Ord a) => Semigroup (LocationAlignment a)

deriving via (M.MonoidalIntMap (V.Vector CellPos)) instance (Ord a) => Monoid (LocationAlignment a)

makeLenses ''LocationAlignment
makePrisms ''LocationAlignment

newtype CellSummaries v a = CellSummaries {_byRegion :: v a}

{- | this is a very inefficient way to update the summaries as we come across them
i.e. to use this, you have to create a singleton summary where every entry is mempty except
the one you want to update, then fold. except because we're zipping over and over,
the generated machine code will involve a bunch of loops over mostly empty vectors.
so instead, there's an `addToSummary` function below that updates the summaries for
each region by indexing the vector and `(<> a)` the value to be combined.
-}
instance (VG.Vector v a, Semigroup a) => Semigroup (CellSummaries v a) where
    x <> y = CellSummaries $ VG.zipWith (<>) (_byRegion x) (_byRegion y)
    {-# INLINE (<>) #-}

instance (VG.Vector v a, Monoid a) => Monoid (CellSummaries v a) where
    mempty = CellSummaries (VG.replicate 9 mempty)
    {-# INLINE mempty #-}

data Contradictions a = Contradictions
    { _emptyLocs :: !(Union (CellSet Word8))
    , _possLocs :: !(BM.BitMap a (Union (CellSet Word8)))
    , _knownLocs :: !(BM.BitMap a (Sum Int))
    }
    deriving (Generic)

instance VU.IsoUnbox (Contradictions a) (Union (CellSet Word8), BM.BitMap a (Union (CellSet Word8)), BM.BitMap a (Sum Int)) where
    toURepr (Contradictions e p k) = (e, p, k)
    fromURepr (e, p, k) = Contradictions e p k

newtype instance VU.MVector s (Contradictions a)
    = MV_Contradictions (VU.MVector s (Union (CellSet Word8), BM.BitMap a (Union (CellSet Word8)), BM.BitMap a (Sum Int)))

newtype instance VU.Vector (Contradictions a)
    = V_Contradictions (VU.Vector (Union (CellSet Word8), BM.BitMap a (Union (CellSet Word8)), BM.BitMap a (Sum Int)))

deriving via
    (Contradictions a `VU.As` (Union (CellSet Word8), BM.BitMap a (Union (CellSet Word8)), BM.BitMap a (Sum Int)))
    instance
        (Enum a, Bounded a, KnownNat (BM.BucketCount a)) => MVG.MVector MVU.MVector (Contradictions a)

deriving via
    (Contradictions a `VU.As` (Union (CellSet Word8), BM.BitMap a (Union (CellSet Word8)), BM.BitMap a (Sum Int)))
    instance
        (Enum a, Bounded a, KnownNat (BM.BucketCount a)) => VG.Vector VU.Vector (Contradictions a)

instance (Enum a, Bounded a, KnownNat (BM.BucketCount a)) => VU.Unbox (Contradictions a)

instance (BM.Bucketed a a) => Eq (Contradictions a) where
    (Contradictions e p k) == (Contradictions e' p' k') = e == e' && p == p' && k == k'

instance (BM.Bucketed a a) => Ord (Contradictions a) where
    (Contradictions e p k) `compare` (Contradictions e' p' k') = e `compare` e' <> p `compare` p' <> k `compare` k'

instance (Ord a, BM.Bucketed a a) => Semigroup (Contradictions a) where
    Contradictions e p k <> Contradictions e' p' k' = Contradictions (e <> e') (p <> p') (k <> k')
    {-# INLINE CONLIKE (<>) #-}

instance (Ord a, BM.Bucketed a a) => Monoid (Contradictions a) where
    mappend = (<>)
    {-# INLINE mappend #-}
    mempty = Contradictions mempty mempty mempty
    {-# INLINE mempty #-}

intoPoss ::
    Into VU.MVector (BM.BitMap a (Union (CellSet Word8)))
    -> Into VU.MVector (Contradictions a)
intoPoss (Into f) = Into \(MV_Contradictions (MV_3 _ _ ps _)) i -> f ps i

intoKnown ::
    Into VU.MVector (BM.BitMap a (Sum Int))
    -> Into VU.MVector (Contradictions a)
intoKnown (Into f) = Into \(MV_Contradictions (MV_3 _ _ _ ks)) i -> f ks i

intoEmpty ::
    Into VU.MVector (Union (CellSet Word8))
    -> Into VU.MVector (Contradictions a)
intoEmpty (Into f) = Into \(MV_Contradictions (MV_3 _ es _ _)) i -> f es i

makeLenses ''Contradictions

data RegionSummaries v a = RegionSummaries
    { _rows :: !(CellSummaries v a)
    , _columns :: !(CellSummaries v a)
    , _boxes :: !(CellSummaries v a)
    }

instance (VG.Vector v a, Monoid a) => Default (CellSummaries v a) where
    def = CellSummaries (VG.replicate 9 mempty)
    {-# INLINE def #-}

instance (VG.Vector v a, Monoid a) => Default (RegionSummaries v a) where
    def = RegionSummaries def def def
    {-# INLINE def #-}

makeLenses ''CellSummaries
makeLenses ''RegionSummaries

ixSummary :: (VG.Vector v a) => Word8 -> Traversal' (CellSummaries v a) a
ixSummary i = byRegion . vectorIx (fromIntegral (i - 1))
{-# INLINE ixSummary #-}

type instance IxValue (CellSummaries v a) = a

type instance Index (CellSummaries v a) = Word8

instance (VG.Vector v a) => Ixed (CellSummaries v a) where
    ix i =
        lens
            (\(CellSummaries v) -> v VG.! (fromIntegral i - 1))
            (\(CellSummaries v) b -> CellSummaries (VG.unsafeUpd v [(fromIntegral i, b)]))
    {-# INLINE ix #-}

type instance IxValue (RegionSummaries v a) = CellSummaries v a

type instance Index (RegionSummaries v a) = RegionIndicator

instance (VG.Vector v a) => Ixed (RegionSummaries v a) where
    ix Row = rows
    ix Column = columns
    ix Box = boxes
    {-# INLINE ix #-}

mapCellSummaries :: (VG.Vector v a, VG.Vector v b) => (a -> b) -> CellSummaries v a -> CellSummaries v b
mapCellSummaries f (CellSummaries cs) = CellSummaries (VG.map f cs)
{-# INLINE mapCellSummaries #-}

mapRegionSummaries :: (VG.Vector v a, VG.Vector v b) => (a -> b) -> RegionSummaries v a -> RegionSummaries v b
mapRegionSummaries f (RegionSummaries rs cs bs) = RegionSummaries (mapCellSummaries f rs) (mapCellSummaries f cs) (mapCellSummaries f bs)
{-# INLINE mapRegionSummaries #-}

imapCellSummaries ::
    (VG.Vector v a, VG.Vector v b) => (Int -> a -> b) -> CellSummaries v a -> CellSummaries v b
imapCellSummaries f (CellSummaries cs) = CellSummaries (VG.imap (f . (+ 1)) cs)
{-# INLINE imapCellSummaries #-}

imapRegionSummaries ::
    (VG.Vector v a, VG.Vector v b) => (RegionIndicator -> Int -> a -> b) -> RegionSummaries v a -> RegionSummaries v b
imapRegionSummaries f (RegionSummaries rs cs bs) = RegionSummaries (imapCellSummaries (f Row) rs) (imapCellSummaries (f Column) cs) (imapCellSummaries (f Box) bs)
{-# INLINE imapRegionSummaries #-}

{- | assuming the monoid instance for `m` is associative, this function provides an `ifoldl'` function that can be used over an entire
grid to calculate a summary of the grid, organized by region. rather than using the inefficient `Monoid` instance on `CellSummaries`,
it instead updates each region the cell belongs to by indexing `CellSummaries` to get the current summary of each region type and
updates it by `mappend`ing `m` on the right. this relies on the associativity of the `Monoid` instance for `m`. a non-law abiding
`Monoid` instance won't produce the expected results.
-}
addToSummary ::
    forall m v s.
    (Monoid m, MVG.MVector v m) =>
    CellPos
    -> (v (MVG.PrimState (ST s)) m, v (MVG.PrimState (ST s)) m, v (MVG.PrimState (ST s)) m)
    -> AcrossRegion (Into v m)
    -> ST s (v (MVG.PrimState (ST s)) m, v (MVG.PrimState (ST s)) m, v (MVG.PrimState (ST s)) m)
addToSummary (r, c, b) (rs, cs, bs) m = upd Row rs r *> upd Column cs c *> upd Box bs b $> (rs, cs, bs)
  where
    upd ri vs i = runInto (m ri i) vs (fromIntegral i - 1)
{-# INLINE addToSummary #-}

{- | produce a summary for an entire grid. takes the `Grid` vector and a function that maps each `Cell` to three Monoidal summary types, carrying an index that
provides the necessary information about the `Cell`'s `Row`\/`Column`\/`Box`. the summary types chosen determines the information available at the end of the fold.
for example, mapping each `Cell` to a singleton `CellSet` of `Known` digits wrapped in a `Union` newtype will produce the set of already known digits
in each `Row`\/`Column`\/`Box`.
-}
summaryOf ::
    forall mv1 mv2 mv3 v1 v2 v3 a m1 m2 m3 c s.
    ( Monoid m1
    , Monoid m2
    , Monoid m3
    , mv1 ~ VG.Mutable v1
    , mv2 ~ VG.Mutable v2
    , mv3 ~ VG.Mutable v3
    , Enum a
    , Bounded a
    , VG.Vector v1 m1
    , VG.Vector v2 m2
    , VG.Vector v3 m3
    ) =>
    IndexedFold CellPos s c
    -> Fold c (AcrossRegion (Into mv1 m1))
    -> Fold c (AcrossRegion (Into mv2 m2))
    -> Fold c (AcrossRegion (Into mv3 m3))
    -> s
    -> (RegionSummaries v1 m1, RegionSummaries v2 m2, RegionSummaries v3 m3)
summaryOf l m1 m2 m3 s = runST $ initialize3x3 >>= flip (ifoldlMOf l ins) s >>= mkSumms
  where
    initialize = MVG.replicate (valueCount @a) mempty
    initialize3 = (,,) <$> initialize <*> initialize <*> initialize
    initialize3x3 = (,,) <$> initialize3 <*> initialize3 <*> initialize3

    add loc summs = foldOf >>>> addToSummary loc summs
    ins loc (s1, s2, s3) a = (,,) <$> add loc s1 m1 a <*> add loc s2 m2 a <*> add loc s3 m3 a

    mkCs v' = CellSummaries <$> VG.unsafeFreeze v'
    mkSumm (r, c, b) = RegionSummaries <$> mkCs r <*> mkCs c <*> mkCs b
    mkSumms (s1, s2, s3) = (,,) <$> mkSumm s1 <*> mkSumm s2 <*> mkSumm s3
{-# INLINE summaryOf #-}

-- | apply updates derived from `RegionSummaries` to `s` as determined by the function `f` at each position (`CellPos`, `Cell`) in `s`.
applySummary ::
    (VG.Vector v b, VU.Unbox a, Monoid c) =>
    (b -> c) -> (c -> CellPos -> a -> a) -> Lens' s (VU.Vector a) -> RegionSummaries v b -> s -> s
applySummary mk f sel summs = sel . cells %@~ (toSumms >>= f)
  where
    getSummary !rl !i = mk ((summs ^. rl . byRegion) VG.! (fromIntegral i - 1))
    toSumms (!r, !c, !b) = getSummary rows r <> getSummary columns c <> getSummary boxes b
{-# INLINE applySummary #-}

{- | apply updates derived from `RegionSummaries` to `s` as determined by the function `f` at each position (`CellPos`, `Cell`) in `s`
with access to all summaries
-}
applySummary' ::
    (VG.Vector v b, VU.Unbox a) =>
    (RegionSummaries v b -> CellPos -> a -> a) -> Lens' s (VU.Vector a) -> RegionSummaries v b -> s -> s
applySummary' f sel summs = sel . cells %@~ f summs
{-# INLINE applySummary' #-}

-- | apply updates for a region across the entire region, folding grid updates across all regions
applyRegionalSummary ::
    (VG.Vector v b, VU.Unbox a) => (RegionIndicator -> Int -> s -> b -> s) -> RegionSummaries v b -> s -> s
applyRegionalSummary f summs = applyAcross Row . applyAcross Column . applyAcross Box
  where
    applyAcross ri s = ifoldlOf' (ix ri . byRegion . vectorTraverse) (f ri) s summs

explainSummary ::
    (VG.Vector v b, Ord a) => (RegionIndicator -> Int -> b -> [ExplainDesc a]) -> RegionSummaries v b -> [ExplainDesc a]
explainSummary f summs = nubOrd . sort $ explainAcross Row <> explainAcross Column <> explainAcross Box
  where
    explainAcross ri = ifoldMapOf (ix ri . byRegion . vectorTraverse) (f ri) summs
{-# INLINE explainSummary #-}

cellSetList :: (Enum a, Bounded a) => Iso' [a] (CellSet a)
cellSetList = iso (CellSet . A.BS.fromList) (A.BS.toList . _bitSet)
{-# INLINE cellSetList #-}

-- | creates an update set by concatenating `CellSummaries` for a given cell position
updateSet :: (VG.Vector v b, Monoid b) => RegionSummaries v b -> CellPos -> b
updateSet summs (r, c, b) = summs ^. ix Row . ix r <> summs ^. ix Column . ix c <> summs ^. ix Box . ix b
{-# INLINE updateSet #-}

cellUpdating ::
    (VG.Vector v b) => (CellPos -> RegionSummaries v b -> Maybe a) -> IndexedFold CellPos (RegionSummaries v b) a
cellUpdating f = ifolding (\summs -> V.mapMaybe (\loc -> fmap (loc,) (f loc summs)) allIndicesV)
{-# INLINE cellUpdating #-}

-- this doesn't include everything... need to figure out how to make the tuples search fit into this scheme
data ExplainDesc a
    = AlreadyKnown !RegionIndicator !Int !(A.BS.BitSet a)
    | SinglePoss !RegionIndicator !Int !a
    | SingleLoc !RegionIndicator !Int !(A.BS.BitSet a)
    | LookedForPointing
    | TupleDesc !RegionIndicator !Int !(A.BS.BitSet a) !(A.BS.BitSet a)
    deriving (Eq, Ord, Generic)

instance (TextShow a, Enum a, Bounded a) => TextShow (ExplainDesc a) where
    showb (AlreadyKnown ri i cs) = "In " <> showb ri <> " " <> showb (i + 1) <> ": " <> showb (A.BS.toList cs) <> " are already known."
    showb (SinglePoss ri i d) = "In  " <> showb ri <> " " <> showb (i + 1) <> ": cell can only take a single value, " <> showb d
    showb (SingleLoc ri i cs) = "Hidden Single in " <> showb ri <> " " <> showb (i + 1) <> ": " <> showb (A.BS.toList cs)
    showb LookedForPointing = "Looked for Pointing"
    showb (TupleDesc ri i locs cs) =
        "Found Tuple {cells="
            <> showbListWith (showLocB . toCellPos i . fromEnum) (A.BS.toList locs)
            <> ", digits="
            <> showb (A.BS.toList cs)
            <> "}"
      where
        toCellPos major minor = (ri, major, minor) ^. re _majorMinor . _2

instance (TextShow a, Enum a, Bounded a) => Show (ExplainDesc a) where
    show = toString . showb

explainKnowns :: (Enum a, Bounded a, TextShow a) => RegionIndicator -> Int -> Union (CellSet a) -> [ExplainDesc a]
explainKnowns ri i (Union (CellSet cs))
    | cs /= A.BS.empty && cs /= completeDigitSet = [AlreadyKnown ri i cs]
    | otherwise = []
{-# INLINE explainKnowns #-}

updateFromKnowns :: (Enum a, VU.Unbox a) => Union (CellSet a) -> CellPos -> Cell a -> Cell a
updateFromKnowns (Union (CellSet !updates)) _ = _Possibly . _CellSet %~ (A.BS.\\ updates)
{-# INLINE updateFromKnowns #-}

maybeMarkKnown :: (VU.IsoUnbox a Word16) => Cell a -> Maybe a -> Cell a
maybeMarkKnown cell = const cell & outside _Just .~ mkKnown
{-# INLINE maybeMarkKnown #-}

updateFromNakedSingles ::
    (VU.Unbox a, Enum a, Bounded a, VU.IsoUnbox a Word16) => b -> CellPos -> Cell a -> Cell a
updateFromNakedSingles _ _ = whenSingletonPoss <**> maybeMarkKnown
  where
    isSingleton cs = A.BS.size cs == 1
    whenSingletonPoss = const Nothing & outside (_Possibly . _CellSet . filtered isSingleton) .~ A.BS.first
{-# INLINE updateFromNakedSingles #-}

explainNakedSingles ::
    (Enum a, Bounded a, TextShow a, VU.Unbox a) =>
    RegionIndicator -> Int -> Union (CellSet a) -> [ExplainDesc a]
explainNakedSingles ri i ds = ds ^.. _Union . _CellSet . bsfolded . to (SinglePoss ri i)
{-# INLINE explainNakedSingles #-}

singlePossibility ::
    (VU.Unbox a, Enum a, Bounded a) => IndexedFold CellPos (CellPos, Cell a) (RegionIndicator -> Word8 -> Union (CellSet a))
singlePossibility = iconstantly $ ifolding (Identity . over _2 singlePoss)
  where
    singlePoss = Union . CellSet . A.BS.bitSetOf (_Possibly . _CellSet . filtered ((== 1) . A.BS.size) . bsfolded)
{-# INLINE singlePossibility #-}

filterSummaryByCount ::
    (VG.Vector v (BM.BitMap k (Sum a)), Eq a, VU.Unbox a, Num a, Enum k, Bounded k, KnownNat (BM.BucketCount k)) =>
    RegionIndicator
    -> a
    -> RegionSummaries v (BM.BitMap k (Sum a))
    -> RegionSummaries v (BM.BitMap k (Sum a))
filterSummaryByCount ri c = ix ri . byRegion %~ VG.map (BM.filter (== Sum c))
{-# INLINE filterSummaryByCount #-}

filterSummariesByCount ::
    (VG.Vector v (BM.BitMap k (Sum a)), Eq a, VU.Unbox a, Num a, Enum k, Bounded k, KnownNat (BM.BucketCount k)) =>
    a -> RegionSummaries v (BM.BitMap k (Sum a)) -> RegionSummaries v (BM.BitMap k (Sum a))
filterSummariesByCount c = filterSummaryByCount Row c . filterSummaryByCount Column c . filterSummaryByCount Box c
{-# INLINE filterSummariesByCount #-}

{- | find the first value in the intersection between a `Cell`'s possibilities and a set of `Digit`s.
if the `Cell` is already `Known`, or if the intersection is empty, give back the the original `Cell`.
if a value could be found, that value is marked as `Known`.

this works because the provided set of
`Digit`s is exactly those values that only have a single home in the `Cell`'s `Row`\/`Column`\/`Box`.
we ignore the possibility of multiple values needing to live in the same `Cell` here because this is
handled during contradiction checking.
-}
markUniqueKnown :: (Enum a, Bounded a, VU.IsoUnbox a Word16) => CellSet a -> Cell a -> Cell a
markUniqueKnown (CellSet cs) = intersect <**> maybeMarkKnown
  where
    intersect = const Nothing & outside (_Possibly . _CellSet) .~ A.BS.first . A.BS.intersection cs
{-# INLINE markUniqueKnown #-}

{- | find `Digit`s in each `Row`\/`Column`\/`Box` that can take only a single position and set those `Cell`s to that `Digit`.
this function assumes the `RegionSummaries` has already been filtered such that it only contains those entries where `Digit`s can
only take a single position.
-}
updateFromHiddenSingles ::
    (Enum a, VU.Unbox a, VU.IsoUnbox a Word16, Bounded a, Ord a) =>
    Union (CellSet a) -> CellPos -> Cell a -> Cell a
updateFromHiddenSingles = const . (markUniqueKnown . view _Union)
{-# INLINE updateFromHiddenSingles #-}

mkHiddenSinglesUpd ::
    (Enum a, Bounded a, KnownNat (BM.BucketCount a), VU.Unbox a) => BM.BitMap a (Sum Word16) -> Union (CellSet a)
mkHiddenSinglesUpd = Union . CellSet . view BM.keySet
{-# INLINE mkHiddenSinglesUpd #-}

explainHiddenSingles ::
    (Enum a, TextShow a, Ord a, Bounded a, VU.Unbox a) =>
    RegionIndicator -> Int -> BM.BitMap a (Sum Word16) -> [ExplainDesc a]
explainHiddenSingles ri i summ
    | not (BM.null summ) =
        [SingleLoc ri i (summ ^. BM.keySet)]
    | otherwise = []
{-# INLINE explainHiddenSingles #-}

enumerated :: (Enum a) => Iso' Int a
enumerated = iso toEnum fromEnum
{-# INLINE enumerated #-}

type AcrossRegion m = RegionIndicator -> Word8 -> m

constantly :: (Monoid m) => Fold s m -> Fold s (AcrossRegion m)
constantly l = folding @Identity (pure . const . const . foldOf l)
{-# INLINE constantly #-}

iconstantly :: (Monoid m) => IndexedFold i (i, s) m -> IndexedFold i (i, s) (AcrossRegion m)
iconstantly l = ifolding @Identity (\(i, s) -> pure (i, const (const (foldOf l (i, s)))))
{-# INLINE iconstantly #-}

appending ::
    (MVG.MVector mv m, Semigroup m) =>
    Getter (AcrossRegion m) (AcrossRegion (Into mv m))
appending = to (>>>> append)
{-# INLINE appending #-}

-- | a `Fold` that tabulates the values already `Known` across the `Cell`'s `Row`/`Column`/`Box`
knowns ::
    (Enum a, Bounded a, VU.IsoUnbox a Word16) => IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Union (CellSet a)))
knowns = iconstantly $ ifolding (Identity . over _2 (Union . CellSet . A.BS.bitSetOf _Known))
{-# INLINE knowns #-}

monoidalMapOf :: IndexedFold Int s a -> s -> M.MonoidalIntMap a
monoidalMapOf l = ifoldlOf' (inline l) (flip . M.insert) M.empty
{-# INLINE monoidalMapOf #-}

monoidalMapOf' :: (Ord k) => IndexedFold k s a -> s -> MMS.MonoidalMap k a
monoidalMapOf' l = ifoldlOf' (inline l) (flip . MMS.insert) MMS.empty
{-# INLINE monoidalMapOf' #-}

digitCounting :: (Integral c) => IndexedFold a a (Sum c)
digitCounting = ito (,Sum 1)
{-# INLINE digitCounting #-}

-- | a `Fold` producing a map for each `Cell` that tracks how many possible locations for a value remain, across it's `Row`\/`Column`\/`Box`
countedPoss ::
    forall a.
    (Enum a, Bounded a, Ord a, VU.IsoUnbox a Word16, KnownNat (BM.BucketCount a)) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (BM.BitMap a (Sum Word16)))
countedPoss = iconstantly $ ifolding @Identity (pure . over _2 (BM.bitMapOf countDigits))
  where
    countDigits = _Possibly . _CellSet . bsfolded . digitCounting
{-# INLINE countedPoss #-}

{- | a `Fold` producing a map for each `Cell` that tracks how many times a value has been marked as Known, across it's `Row`\/`Column`\/`Box`
this should never exceed 1!
-}
countedKnowns ::
    (Enum a, Bounded a, KnownNat (BM.BucketCount a), Ord a, VU.IsoUnbox a Word16) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (BM.BitMap a (Sum Int))))
countedKnowns = iconstantly $ ifolding (Identity . over _2 (BM.bitMapInto (_Known . digitCounting)))
{-# INLINE countedKnowns #-}

-- | a `Fold` producing a map of digit locations within a region of the grid
valueAlignment ::
    forall a. (Enum a, Bounded a, Ord a) => IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (LocationAlignment a))
valueAlignment = iconstantly $ ifolding (uncurry mk)
  where
    mk = (.) <$> (,) <*> allocateLocs >>>> Identity
    allocateLocs loc cell =
        LocationAlignment $
            foldlOf' (_Possibly . _CellSet . bsfolded . from enumerated) (\r d -> M.insert d (V.singleton loc) r) M.empty cell
{-# INLINE valueAlignment #-}

{- | compose two `Fold`s operating on the same element type but that need access to the index from the parent `Traversal`.
the `Fold`s will need to receive the index from the parent `Traversal` via `withIndex`, so the indexed functions the
`Fold`s are built out of should be uncurried. this trick only works for `Fold`s. `IndexedFold`s that have their own
indices cannot be composed in this way as their separate internal indices need to be composed in some way, even when
they produce different numbers of elements.

because this operator folds down to `Monoid`s on both sides of the pair, the values it produces are indexed by the parent
`Traversal` -- it produces a single paired value for every element of the parent `Traversal`.
-}
(<|.|>) ::
    (Monoid m) =>
    Fold (i, s) (AcrossRegion m) -> Fold (i, s) (AcrossRegion m) -> IndexedFold i (i, s) (AcrossRegion m)
m <|.|> m' = ifolding @Identity (\(i, s) -> pure (i, foldOf m (i, s) <> foldOf m' (i, s)))
{-# INLINE (<|.|>) #-}

infixr 8 <|.|>

{- | this operator is the same as `<|.|>` but it takes a fold that doesn't need access to the parent `Traversal`'s index on
the left.
-}
(|.>) ::
    (Monoid m) =>
    Fold s (AcrossRegion m) -> Fold (i, s) (AcrossRegion m) -> IndexedFold i (i, s) (AcrossRegion m)
m |.> m' = ifolding @Identity (\(i, s) -> pure (i, foldOf m s <> foldOf m' (i, s)))
{-# INLINE (|.>) #-}

infixr 9 |.>

{- | this operator is the same as `<|.|>` but it takes a `Fold` that doesn't need access to the parent `Traversal`'s index on
the right.
-}
(<.|) ::
    (Monoid m) =>
    Fold (i, s) (AcrossRegion m) -> Fold s (AcrossRegion m) -> IndexedFold i (i, s) (AcrossRegion m)
m <.| m' = ifolding @Identity (\(i, s) -> pure (i, foldOf m (i, s) <> foldOf m' s))
{-# INLINE (<.|) #-}

infixr 9 <.|

{- | this operator is the same as `<|.|>` but it takes a `Fold` that doesn't need access to the parent `Traversal`'s index on
both sides.
-}
(|.|) ::
    (Monoid m) =>
    Fold s (AcrossRegion m) -> Fold s (AcrossRegion m) -> IndexedFold i (i, s) (AcrossRegion m)
m |.| m' = ifolding @Identity (\(i, s) -> pure (i, foldOf m s <> foldOf m' s))
{-# INLINE (|.|) #-}

infixr 8 |.|

type SummaryRecord m a = (Contradictions a, Union (CellSet a), m)

ortho :: RegionIndicator -> CellPos -> Union (CellSet Word8)
ortho ri loc = Union (CellSet (A.BS.singleton (fromIntegral minor)))
  where
    minor = (ri, loc) ^. _majorMinor . _3

ortho' :: (Enum a, Bounded a) => RegionIndicator -> CellPos -> A.BS.BitSet a
ortho' ri loc = (ri, loc) ^. _majorMinor . _3 . to (+ negate 1) . enumerated & A.BS.singleton

noPossibilities ::
    (Enum a, VU.IsoUnbox a Word16) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (Union (CellSet Word8))))
noPossibilities = ifolding @Maybe (\(loc, cell) -> (loc, mk loc) <$ ensure cond cell)
  where
    mk = flip ortho >>>> const . append
    cond = (&&) <$> is (_Possibly . _CellSet . filtered (== mempty)) <*> isn't _Known
{-# INLINE noPossibilities #-}

possibilitiesWithLoc ::
    forall a.
    (Enum a, Bounded a, Ord a, KnownNat (BM.BucketCount a)) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (BM.BitMap a (Union (CellSet Word8)))))
possibilitiesWithLoc = ifolding (\(loc, cell) -> Identity (loc, posses loc cell))
  where
    posses :: CellPos -> Cell a -> RegionIndicator -> Word8 -> Into MVU.MVector (BM.BitMap a (Union (CellSet Word8)))
    posses loc cell ri = const $ BM.bitMapInto (_Possibly . _CellSet . bsfolded . ito (,ortho ri loc)) cell
{-# INLINE possibilitiesWithLoc #-}

digitLocations ::
    forall a.
    (Enum a, Bounded a, Ord a) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (MMS.MonoidalMap a (A.BS.BitSet a)))
digitLocations = ifolding (\(loc, cell) -> Identity (loc, posses loc cell))
  where
    posses :: CellPos -> Cell a -> RegionIndicator -> Word8 -> MMS.MonoidalMap a (A.BS.BitSet a)
    posses loc cell ri = const $ monoidalMapOf' (_Possibly . _CellSet . bsfolded . ito (,ortho' ri loc)) cell
{-# INLINE digitLocations #-}

possibilities ::
    forall a.
    (Enum a, Bounded a, Ord a) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (MMS.MonoidalMap a (A.BS.BitSet a)))
possibilities = ifolding (\(loc, cell) -> Identity (loc, posses loc cell))
  where
    l ri loc = (ri, loc) ^. _majorMinor . _3 . to (+ negate 1) . enumerated @a
    posses :: CellPos -> Cell a -> RegionIndicator -> Word8 -> MMS.MonoidalMap a (A.BS.BitSet a)
    posses loc cell ri = const $ monoidalMapOf' (_Possibly . _CellSet . ito (l ri loc,)) cell
{-# INLINE possibilities #-}

contradictions ::
    (Enum a, Bounded a, Ord a, KnownNat (BM.BucketCount a), VU.IsoUnbox a Word16) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (Contradictions a)))
contradictions =
    noPossibilities
        <. to (>>>> intoEmpty)
        <|.|> possibilitiesWithLoc
        <. to (>>>> intoPoss)
        <|.|> countedKnowns
        <. to (>>>> intoKnown)
{-# INLINE contradictions #-}

-- | track each `Digit` to see if it has been placed in a single region.
type Solved a = Union (CellSet a)

type Summary v m a =
    (RegionSummaries VU.Vector (Contradictions a), RegionSummaries VU.Vector (Solved a), RegionSummaries v m)

type ValueConstraint a =
    ( VU.Unbox a
    , VU.IsoUnbox a Word16
    , VU.Unbox a
    , Enum a
    , Bounded a
    , Ord a
    , TextShow a
    , Hashable a
    , NFData a
    , KnownNat (BM.BucketCount a)
    )

{- | provides three summaries:
  1. a summary to check whether the grid is contradicted
  2. a summary to check whether the grid is solved
  3. the requested summary for the simplifier
-}
summarizeWithContradictions ::
    forall mv v a m s.
    ( mv ~ VG.Mutable v
    , VG.Vector v m
    , IsoUnbox a Word16
    , Ord a
    , BM.Bucketed a a
    , Monoid m
    ) =>
    IndexedTraversal' CellPos s (Cell a) -> Fold (CellPos, Cell a) (AcrossRegion (Into mv m)) -> s -> Summary v m a
summarizeWithContradictions l = summaryOf @MVU.MVector @MVU.MVector @mv @VU.Vector @VU.Vector @v @a (l . withIndex) contradictions solved
{-# INLINE summarizeWithContradictions #-}

solved ::
    (Enum a, Bounded a, VU.IsoUnbox a Word16) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (Solved a)))
solved = knowns <. appending
{-# INLINE solved #-}

regionIndices :: forall a. (Enum a, Bounded a) => V.Vector Int
regionIndices = V.generate (valueCount @a) id

-- | check each `Row`, `Column`, and `Box` in the `Grid` to see if it has been solved.
checkSolved :: (VG.Vector VU.Vector a, Enum a, Bounded a) => RegionSummaries VU.Vector (Solved a) -> Bool
checkSolved summs = checkAcross Row && checkAcross Column && checkAcross Box
  where
    checkAcross ri = VU.all (== Union setFull) (summs ^. ix ri . byRegion)
{-# INLINE checkSolved #-}

-- | a description of a single contradiction suitable for output
data ContradictionDesc i a
    = DigitRepeats !a !RegionIndicator !i
    | SharedCell !a !a !CellPos
    | CannotPlace !a !RegionIndicator !i
    | NoFillForCell !CellPos
    deriving (Eq, Ord, Generic)

instance (NFData i, NFData a) => NFData (ContradictionDesc i a)

instance (Hashable i, Hashable a) => Hashable (ContradictionDesc i a)

instance (TextShow a, TextShow i, Num i) => TextShow (ContradictionDesc i a) where
    showb (DigitRepeats a ri i) = "Repeats " <> showb a <> " in " <> showb ri <> " " <> showb (i + 1)
    showb (SharedCell a a' loc) = "digits must occupy the same cell: digits: " <> showb a <> ", " <> showb a' <> ", in cell " <> showLocB loc
    showb (CannotPlace a ri i) = "Cannot place " <> showb a <> " in " <> showb ri <> " " <> showb (i + 1)
    showb (NoFillForCell loc) = "no fill for cell: " <> showLocB loc

instance (TextShow a, TextShow i, Num i) => Show (ContradictionDesc i a) where
    show = toString . showb

-- digitsForcedIntoCells ::
--     forall a.
--     (Ord a, Hashable a, Enum a, NFData a) =>
--     HS.HashSet (ContradictionDesc Int a)
--     -> RegionIndicator
--     -> Int
--     -> M.MonoidalIntMap (Union (CellSet Word8))
--     -> M.MonoidalIntMap (Sum Int)
--     -> HS.HashSet (ContradictionDesc Int a)
-- digitsForcedIntoCells !res !ri !i !poss !known = ifoldl' describe res singletonsByLoc
--   where
--     sel = itraversed <. _Union . _CellSet
--     whenSingleton d ps = A.BS.size ps == 1 && M.lookup d known < Just 1
--     singletonSel =
--         sel . ifiltered whenSingleton <. bsfolded . from enumerated . to (ri,i,) . from _majorMinor . _2
--     {-# INLINE singletonSel #-}
--     mergeSingletons d r loc = HM.insert loc (d : concat (HM.lookup loc r)) r
--     !singletonsByLoc = ifoldlOf' (reindexed toEnum singletonSel) mergeSingletons HM.empty poss
--     describe loc r = \case
--         d : d' : _ -> HS.insert (SharedCell d d' loc) r
--         _ -> r
-- {-# SPECIALIZE digitsForcedIntoCells ::
--     HS.HashSet (ContradictionDesc Int Digit)
--     -> RegionIndicator
--     -> Int
--     -> M.MonoidalIntMap (Union (CellSet Word8))
--     -> M.MonoidalIntMap (Sum Int)
--     -> HS.HashSet (ContradictionDesc Int Digit)
--     #-}

-- | check if the provided `Digit` has been placed multiple times in the current region, as summarized.
findDigitRepeatsOn ::
    (Hashable a, Enum a) =>
    RegionIndicator -> Int -> a -> Sum Int -> Maybe (ContradictionDesc Int a)
findDigitRepeatsOn !ri !l ~d !known
    | known > 1 = Just $! DigitRepeats d ri l
    | otherwise = Nothing

-- | check if a given `Digit` can be placed in the current region.
digitContradicted ::
    forall a.
    (Enum a, Bounded a, KnownNat (BM.BucketCount a)) =>
    BM.BitMap a (Union (CellSet Word8))
    -> BM.BitMap a (Sum Int)
    -> a
    -> Bool
digitContradicted !poss !known ~d = notKnown && notPossible
  where
    notKnown = BM.lookup d known < Just 1
    notPossible = nullOf (folded . _Union . _CellSet . bsfolded) (BM.lookup d poss)

-- | find `Digit`s that cannot be placed in the current region (as summarized)
findDigitContradiction ::
    (Hashable a, Enum a, Bounded a, KnownNat (BM.BucketCount a)) =>
    RegionIndicator
    -> Int
    -> BM.BitMap a (Union (CellSet Word8))
    -> BM.BitMap a (Sum Int)
    -> a
    -> Maybe (ContradictionDesc Int a)
findDigitContradiction !ri !l !poss !known ~d
    | digitContradicted poss known d = Just $! CannotPlace d ri l
    | otherwise = Nothing

{- | test across a single region for `Contradictions`, appending any that are discovered to the provided starting set of
already discovered `Contradictions`, describing them in the process.
-}
regionalContradictionsTest ::
    forall a.
    (Enum a, Bounded a, Hashable a, KnownNat (BM.BucketCount a)) =>
    RegionIndicator
    -> HS.HashSet (ContradictionDesc Int a)
    -> Int
    -> Contradictions a
    -> HS.HashSet (ContradictionDesc Int a)
regionalContradictionsTest !ri !res !l (Contradictions !empt !poss !known) = digitContradictions
  where
    sel = _Union . _CellSet . bsfolded . from enumerated . to (ri,l,) . from _majorMinor . _2
    maybeIns = flip $ maybe <*> flip HS.insert
    -- !sharedCell = digitsForcedIntoCells res ri l poss known
    !cellContras = foldlOf' sel (flip (HS.insert . NoFillForCell)) res empt
    !repeatedDigits = BM.ifoldl' (flip . (findDigitRepeatsOn ri l >>>> maybeIns)) cellContras known
    !digitContradictions = A.BS.foldl' (flip $ maybeIns . findDigitContradiction ri l poss known) repeatedDigits completeDigitSet
{-# SPECIALIZE regionalContradictionsTest @Digit #-}

{- | check all `Row`s, `Column`s, and `Box`es for `Contradictions`, providing descriptions for any that are found,
suitable for output.
-}
testForContradictions ::
    (Ord a, Enum a, Bounded a, Hashable a, KnownNat (BM.BucketCount a)) =>
    RegionSummaries VU.Vector (Contradictions a) -> HS.HashSet (ContradictionDesc Int a)
testForContradictions !summs = mempty & testAcross Row . testAcross Column . testAcross Box
  where
    testAcross !ri !e = VU.ifoldl' (regionalContradictionsTest ri) e (summs ^. ix ri . byRegion)
{-# INLINE testForContradictions #-}

{- | if the possible locations for a digit within a set are aligned on intersecting sets (i.e. 2 only has two locations within a box and they're in the same column),
then remove that digit from other possible locations along the rest of the intersecting traversal.
-}
digitLocationsAlignedOn ::
    forall a.
    (Enum a, Bounded a, VU.Unbox a, Ord a, TextShow a) =>
    RegionIndicator -> Word8 -> LocationAlignment a -> Grid a -> Grid a
digitLocationsAlignedOn ri i (LocationAlignment possibles) g = foldl' update g (digitRange @a)
  where
    l = case ri of
        Row -> rowAt (fromIntegral i)
        Column -> colAt (fromIntegral i)
        Box -> boxAt (fromIntegral i)
    check = \cases
        Row d -> maybe False (allSame sameRow) (locs d)
        Column d -> maybe False (allSame sameCol) (locs d)
        Box d -> maybe False (allSame sameBox) (locs d)
    locs d = possibles ^? ix d
    mkL ri' =
        folding
            ( \i' ->
                Identity $
                    g & case ri' of
                        Row -> rowAt i' @\\ l
                        Column -> colAt i' @\\ l
                        Box -> boxAt i' @\\ l
            )
    disjointInds d
        | ri /= Row && check Row d = locs d ^? _Just . _head . _1 . mkL Row
        | ri /= Column && check Column d = locs d ^? _Just . _head . _2 . mkL Column
        | ri /= Box && check Box d = locs d ^? _Just . _head . _3 . mkL Box
        | otherwise = Nothing
    update g' d = case disjointInds d of
        Just m -> removePossibilitiesOfOn (runIndexedTraversal m) (folded . enumerated) [d] g'
        Nothing -> g'
{-# INLINE digitLocationsAlignedOn #-}

simplifyFromDigitsAligned ::
    forall a.
    (VU.Unbox a, Enum a, Bounded a, Ord a, TextShow a) =>
    Lens' (Grid a) (VU.Vector (Cell a)) -> RegionSummaries V.Vector (LocationAlignment a) -> Grid a -> Grid a
simplifyFromDigitsAligned _ summs = flip (foldl' (\g (ri, i) -> digitLocationsAlignedOn ri i (summFor ri i) g)) wholeGridBySet
  where
    summFor ri i = summs ^. ix ri . ix i
    wholeGridBySet =
        [(ri, i + 1) | ri <- [Row, Column, Box], i <- digitRange @a]

{-# RULES
"unionWith/tipR" forall f t1. MS.unionWithKey f t1 MM.Nil = t1
"unionWith/tipL" forall f t1. MS.unionWithKey f MM.Nil t1 = t1
    #-}
