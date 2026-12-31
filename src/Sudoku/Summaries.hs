{-# LANGUAGE MagicHash #-}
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
import Control.Monad (forM_)
import Control.Monad.ST (ST, runST)
import Data.Containers.ListUtils (nubOrd)
import Data.Default (Default (def))
import Data.Functor (($>))
import Data.Hashable (Hashable)
import Data.List (intersperse, sort)
import Data.Monoid (Sum (..))
import Data.Primitive (ByteArray (..))
import Data.Simdy.Bits (Boolean)
import Data.Simdy.Horizontal (horizontalMax)
import Data.Simdy.Internal.Class (MultiPrim (..))
import Data.Simdy.Internal.VL256 (broadcast)
import Data.Utils (Into (..), append, (>>>>))
import Data.Vector.Generic.Lens (vectorIx, vectorTraverse)
import Data.Vector.Unboxed (IsoUnbox)
import Data.Word (Word16, Word64, Word8)
import Data.Word16Set (bsfolded)
import Foreign (Bits (unsafeShiftR, (.&.), (.|.)), unsafeShiftL)
import GHC.Base (Int (I#), inline)
import GHC.Exts (coerce)
import GHC.Generics (Generic)
import GHC.TypeLits (Nat, natVal)
import GHC.TypeLits.Singletons (KnownNat)
import Language.Haskell.TH.Syntax (Lift (..))
import Sudoku.Cell
import Sudoku.Grid (Geometry, boxH, ensure, size)
import Sudoku.Lanes (
    HasLanes (..),
    Lane,
    bandOf,
    cycleBox,
    flags,
    flipMask,
    foldBox,
    foldRow,
    isTagged,
    keep,
    known,
    laneNumber,
    lineOf,
    loadLane,
    nonZero,
    one,
    onlyWhere,
    positions,
    positions0,
    poss,
    rawWords,
    readLane,
    repeatBoxes,
    repeatFirst,
    single,
    spread,
    spreadBoxes,
    tag,
    writeLane,
    zero,
 )
import TextShow (TextShow (showb), toString)
import TextShow.Data.List (showbListWith)
import Unsafe.Coerce (unsafeCoerce)

import Data.BitMap qualified as BM
import Data.Foldable qualified as F
import Data.HashSet qualified as HS
import Data.IntMap.Internal qualified as MM
import Data.IntMap.Monoidal.Strict qualified as M
import Data.IntMap.Strict qualified as MS
import Data.Map.Monoidal.Strict qualified as MMS
import Data.Simdy.Bits qualified as S
import Data.Simdy.MinMax qualified as S
import Data.Vector qualified as V
import Data.Vector.Generic qualified as VG
import Data.Vector.Generic.Mutable qualified as MVG
import Data.Vector.Primitive qualified as VP
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Base qualified as VUB
import Data.Vector.Unboxed.Mutable qualified as MVU
import Data.Word16Set qualified as BS
import Sudoku.Lanes qualified as L

-- | `BS.BitSet` with all digits marked
completeDigitSet :: forall a. (Enum a, Bounded a) => BS.BitSet a
completeDigitSet = F.foldl' (flip BS.insert) BS.empty [minBound @a .. maxBound @a]
{-# INLINE [47] completeDigitSet #-}

{-# RULES
"completeDigitSet/Digit"
    completeDigitSet @Digit =
        $(lift (F.foldl' (flip BS.insert) BS.empty [minBound .. maxBound @Digit]))
    #-}

newtype Union a = Union {runUnion :: a}
    deriving (Eq, Ord, Generic)

instance IsoUnbox (Union (CellSet a)) Word16 where
    fromURepr = Union . CellSet . BS.BitSet
    toURepr (Union (CellSet (BS.BitSet bs))) = bs

newtype instance VU.MVector s (Union a) = MV_Union (VU.MVector s Word16)

newtype instance VU.Vector (Union a) = V_Union (VU.Vector Word16)

deriving via (Union (CellSet a) `VU.As` Word16) instance MVG.MVector MVU.MVector (Union (CellSet a))

deriving via (Union (CellSet a) `VU.As` Word16) instance VG.Vector VU.Vector (Union (CellSet a))

instance VU.Unbox (Union (CellSet a))

makePrisms ''Union

newtype Intersects a = Intersects {runIntersection :: a} deriving (Eq, Ord, VP.Prim, Generic)

instance IsoUnbox (Intersects (CellSet a)) Word16 where
    fromURepr = Intersects . CellSet . BS.BitSet
    toURepr (Intersects (CellSet (BS.BitSet bs))) = bs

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
    !x `union` !y = coerce $! _bitSet x `BS.union` _bitSet y
    {-# INLINE union #-}
    setEmpty = coerce BS.empty
    {-# INLINE setEmpty #-}
    !x `intersection` !y = coerce $! _bitSet x `BS.intersection` _bitSet y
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

lanesInto :: (HasLanes v) => Lanes v -> BS.BitSet k -> Into VU.MVector (BM.BitMap k v)
lanesInto x k = Into \(BM.MV_BitMap (MVU.MV_2 _ bs ks)) i -> do
    mergeAt (BM.buckets bs) (BM.bucketCount * i) x
    MVU.unsafeModify ks (<> k) i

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

data Seen a = Seen {_atLeastOnce, _atLeastTwice :: {-# UNPACK #-} !(BS.BitSet a)}

type role Seen phantom

deriving instance Generic (Seen a)

deriving instance Eq (Seen a)

deriving instance Ord (Seen a)

instance Semigroup (Seen a) where
    Seen o t <> Seen o' t' =
        Seen (o `BS.union` o') (t `BS.union` t' `BS.union` (o `BS.intersection` o'))
    {-# INLINE (<>) #-}

instance Monoid (Seen a) where
    mempty = Seen BS.empty BS.empty
    {-# INLINE mempty #-}

instance VU.IsoUnbox (Seen a) (BS.BitSet a, BS.BitSet a) where
    toURepr (Seen o t) = (o, t)
    fromURepr (o, t) = Seen o t

newtype instance VU.MVector s (Seen a) = MV_Seen (VU.MVector s (BS.BitSet a, BS.BitSet a))

newtype instance VU.Vector (Seen a) = V_Seen (VU.Vector (BS.BitSet a, BS.BitSet a))

deriving via (Seen a `VU.As` (BS.BitSet a, BS.BitSet a)) instance MVG.MVector MVU.MVector (Seen a)

deriving via (Seen a `VU.As` (BS.BitSet a, BS.BitSet a)) instance VG.Vector VU.Vector (Seen a)

instance VU.Unbox (Seen a)

instance (VU.IsoUnbox (Union a) Word16) => HasLanes (Union a) where
    newtype Lanes (Union a) = UnionLanes Lane
    mapLanes f (UnionLanes x) = UnionLanes (f x)
    mergeAt v j new = do
        let w = rawWords v
        old <- UnionLanes <$> readLane w j
        let !(UnionLanes x) = old <> new
        writeLane w j x
    {-# INLINE mapLanes #-}
    {-# INLINE mergeAt #-}

instance Semigroup (Lanes (Union a)) where
    UnionLanes x <> UnionLanes y = UnionLanes (x S..|. y)
    {-# INLINE (<>) #-}

instance HasLanes (Seen a) where
    data Lanes (Seen a) = SeenLanes !Lane !Lane
    mapLanes f (SeenLanes o t) = SeenLanes (f o) (f t)
    mergeAt (MV_Seen (MVU.MV_2 _ o' t')) j new = do
        let
            os = rawWords o'
            ts = rawWords t'
        old <- SeenLanes <$> readLane os j <*> readLane ts j
        let !(SeenLanes o t) = old <> new
        writeLane os j o *> writeLane ts j t
    {-# INLINE mapLanes #-}
    {-# INLINE mergeAt #-}

instance Semigroup (Lanes (Seen a)) where
    SeenLanes o t <> SeenLanes o' t' =
        let u = o S..|. o'
        in SeenLanes u (t S..|. t' S..|. (o + o' - u))

makeLenses ''Seen

possibilityCounting ::
    (VU.IsoUnbox a Word16, Enum a, Bounded a) =>
    IndexedFold CellPos (CellPos, Cell a) (M.MonoidalIntMap (OccursExactly 1 a))
possibilityCounting = ifolding (Identity . over _2 (ifoldlOf' poss' (flip . M.insert . fromEnum) M.empty))
  where
    poss' = _Possibly . _CellSet . bsfolded . occursTooFew
{-# INLINE possibilityCounting #-}

type LocationAlignment a = BM.BitMap a (BS.BitSet a)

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
    , _possible :: !(BS.BitSet a)
    , _knownDigits :: !(Seen a)
    }
    deriving (Generic, Eq, Ord)

put :: Int -> BS.BitSet b -> Word64
put i (BS.BitSet w) = fromIntegral w `unsafeShiftL` (16 * i)
{-# INLINE put #-}

get :: Int -> Word64 -> BS.BitSet b
get i x = BS.BitSet (fromIntegral (x `unsafeShiftR` (16 * i)))
{-# INLINE get #-}

instance VU.IsoUnbox (Contradictions a) (Union (CellSet Word8), BS.BitSet a, Seen a) where
    toURepr (Contradictions e p k) = (e, p, k)
    fromURepr (e, p, k) = Contradictions e p k
    {-# INLINE toURepr #-}
    {-# INLINE fromURepr #-}

newtype instance VU.MVector s (Contradictions a) = MV_Contradictions (VU.MVector s (Union (CellSet Word8), BS.BitSet a, Seen a))

newtype instance VU.Vector (Contradictions a) = V_Contradictions (VU.Vector (Union (CellSet Word8), BS.BitSet a, Seen a))

deriving via
    (Contradictions a `VU.As` (Union (CellSet Word8), BS.BitSet a, Seen a))
    instance
        MVG.MVector MVU.MVector (Contradictions a)

deriving via
    (Contradictions a `VU.As` (Union (CellSet Word8), BS.BitSet a, Seen a))
    instance
        VG.Vector VU.Vector (Contradictions a)

instance (Enum a, Bounded a) => VU.Unbox (Contradictions a)

instance Semigroup (Contradictions a) where
    Contradictions e p k <> Contradictions e' p' k' = Contradictions (e <> e') (p <> p') (k <> k')
    {-# INLINE (<>) #-}

instance HasLanes (Contradictions a) where
    data Lanes (Contradictions a) = ContraLanes !(Lanes (Union (CellSet Word8))) !(Lanes (BS.BitSet a)) !(Lanes (Seen a))
    mapLanes f (ContraLanes e p k) = ContraLanes (mapLanes f e) (mapLanes f p) (mapLanes f k)
    mergeAt (MV_Contradictions (MVU.MV_3 _ es ps ks)) j (ContraLanes e p k) = mergeAt es j e *> mergeAt ps j p *> mergeAt ks j k
    {-# INLINE mapLanes #-}
    {-# INLINE mergeAt #-}

instance Semigroup (Lanes (Contradictions a)) where
    ContraLanes e p k <> ContraLanes e' p' k' = ContraLanes (e <> e') (p <> p') (k <> k')

instance HasLanes (BS.BitSet a) where
    data Lanes (BS.BitSet a) = BitSetLanes !Lane
    mapLanes f (BitSetLanes bs) = BitSetLanes (f bs)
    mergeAt (BS.MV_BitSet bs) j new = do
        old <- BitSetLanes <$> readLane bs j
        let !(BitSetLanes b) = old <> new
        writeLane bs j b
    {-# INLINE mapLanes #-}
    {-# INLINE mergeAt #-}

instance Semigroup (Lanes (BS.BitSet a)) where
    BitSetLanes bs <> BitSetLanes bs' = BitSetLanes $ bs S..|. bs'
    {-# INLINE (<>) #-}

mergePacked :: Word64 -> Word64 -> Word64
mergePacked x y = x .|. y .|. ((x .&. y .&. 0x0000FFFF00000000) `unsafeShiftL` 16)
{-# INLINE mergePacked #-}

instance (Ord a) => Monoid (Contradictions a) where
    mappend = (<>)
    {-# INLINE mappend #-}
    mempty = Contradictions mempty mempty mempty
    {-# INLINE mempty #-}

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
            (\(CellSummaries v) b -> CellSummaries (VG.unsafeUpd v [(fromIntegral i - 1, b)]))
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

-- | adds one grid row's contribution to the rows, columns and boxes
data Regions mv s m = Regions !(mv s m) !(mv s m) !(mv s m) -- rows, columns, boxes

newtype RowInto mv a m = RowInto (VU.Vector (Cell a) -> Into (Regions mv) m)
    deriving newtype (Semigroup, Monoid)

-- cell at a time: loops over the row's cells and does what `addToSummary` does now
perCell ::
    forall mv m a.
    (MVG.MVector mv m, Geometry a) => IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into mv m)) -> RowInto mv a m
perCell l = RowInto \g -> Into \(Regions rs cs bs) row ->
    forM_ [0 .. size @a - 1] \col -> do
        let
            i = row * size @a + col
            loc@(r, c, b) = rowColumn i
            m = foldOf l (loc, g `VU.unsafeIndex` i)
            upd ri vs j = runInto (m ri j) vs (fromIntegral j - 1)
        upd Row rs r *> upd Column cs c *> upd Box bs b
{-# INLINE perCell #-}

-- whole row at once

mergeRegions ::
    forall a m s.
    (Geometry a, HasLanes m) =>
    (RegionIndicator -> Int -> Lane -> Lanes m) -> Regions VU.MVector s m -> Int -> Lane -> ST s ()
mergeRegions prep (Regions rs cs bs) r row = do
    let band = r `quot` boxH @a
    mergeAt cs 0 (prep Column r row)
    mergeAt bs 0 (mapLanes (onlyWhere (bandOf @a) band . repeatBoxes @a) (foldBox @a (prep Box r row)))
    mergeAt rs 0 (mapLanes (onlyWhere (laneNumber @a) r . repeatFirst) (foldRow @a (foldBox @a (prep Row r row))))
{-# INLINE mergeRegions #-}

perRowAt ::
    forall a m.
    (Geometry a, HasLanes m) =>
    (RegionIndicator -> Int -> Lane -> Lanes m) -> RowInto VU.MVector a m
perRowAt prep = RowInto \g -> Into \regions r -> mergeRegions @a prep regions r (loadLane g r)
{-# INLINE perRowAt #-}

perRow :: forall a m. (Geometry a, HasLanes m) => (Lane -> Lanes m) -> RowInto VU.MVector a m
perRow prep = perRowAt \_ _ -> prep
{-# INLINE perRow #-}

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
    forall v1 v2 a m1 m2 s.
    (Geometry a, Monoid m1, Monoid m2, Enum a, Bounded a, VG.Vector v1 m1, VG.Vector v2 m2) =>
    Lens' s (VU.Vector (Cell a))
    -> RowInto (VG.Mutable v1) a m1
    -> RowInto (VG.Mutable v2) a m2
    -> s
    -> (RegionSummaries v1 m1, RegionSummaries v2 m2)
summaryOf l (RowInto f1) (RowInto f2) g = runST $ initialize3x2 >>= \s -> forM_ [0 .. n - 1] (ins s) *> mkSumms s
  where
    n = size @a
    v = g ^. l
    initialize = MVG.new 16
    initialize3 = Regions <$> initialize <*> initialize <*> initialize
    initialize3x2 = (,) <$> initialize3 <*> initialize3

    ins (s1, s2) row = runInto (f1 v) s1 row *> runInto (f2 v) s2 row

    mkCs v' = CellSummaries . VG.unsafeTake n <$> VG.unsafeFreeze v'
    mkSumm (Regions r c b) = RegionSummaries <$> mkCs r <*> mkCs c <*> mkCs b
    mkSumms (s1, s2) = (,) <$> mkSumm s1 <*> mkSumm s2
{-# INLINE summaryOf #-}

-- copies to 16 slots first, because mapRegionSummaries leaves only 9
loadFlat :: VU.Vector (Union (CellSet a)) -> Lane
loadFlat v = case VP.generate 16 at' of
    VP.Vector (I# off) _ (ByteArray arr) -> indexByteArraySIMD# arr off
  where
    at' i = if i < VU.length v then VU.toURepr (v `VU.unsafeIndex` i) else 0 :: Word16
{-# INLINE loadFlat #-}

rawCells :: VU.MVector s (Cell a) -> L.Vec s
rawCells (MV_Cell (VP.MVector off len arr)) = VP.MVector off len arr
{-# INLINE rawCells #-}

-- | apply updates derived from `RegionSummaries` to `s` as determined by the function `f` at each position (`CellPos`, `Cell`) in `s`.
applySummary ::
    forall a s.
    (Geometry a) =>
    (Lane -> Lane -> Lane) -- updates, cells, new cells
    -> Lens' s (VU.Vector (Cell a))
    -> RegionSummaries VU.Vector (Union (CellSet a))
    -> s
    -> s
applySummary upd l (RegionSummaries (CellSummaries rs) (CellSummaries cs) (CellSummaries bs)) =
    l %~ \g ->
        VU.unsafeTake (n * n) $ VU.create do
            out <- MVU.unsafeNew (n * n + 16 - n) -- room for the last row's spill
            forM_ [0 .. n - 1] \r -> do
                let
                    row = broadcast (VU.toURepr (rs `VU.unsafeIndex` r))
                    box = spreadBoxes @a (r `quot` boxH @a) bxs
                writeLane (rawCells out) (r * n) (upd (row S..|. cols S..|. box) (loadLane g r))
            pure out
  where
    n = size @a
    !cols = loadFlat cs
    !bxs = loadFlat bs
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
cellSetList = iso (CellSet . BS.fromList) (BS.toList . _bitSet)
{-# INLINE cellSetList #-}

-- | creates an update set by concatenating `CellSummaries` for a given cell position
updateSet :: (VG.Vector v b, Monoid b) => RegionSummaries v b -> CellPos -> b
updateSet summs (r, c, b) = summs ^. ix Row . ix r <> summs ^. ix Column . ix c <> summs ^. ix Box . ix b
{-# INLINE updateSet #-}

-- this doesn't include everything... need to figure out how to make the tuples search fit into this scheme
data ExplainDesc a
    = AlreadyKnown !RegionIndicator !Int !(BS.BitSet a)
    | SinglePoss !RegionIndicator !Int !a
    | SingleLoc !RegionIndicator !Int !(BS.BitSet a)
    | PointingDesc !a ![(RegionIndicator, Int)] !RegionIndicator !Int ![CellPos]
    | TupleDesc !RegionIndicator !Int !(BS.BitSet a) !(BS.BitSet a)
    deriving (Eq, Ord, Generic)

instance (TextShow a, Enum a, Bounded a) => TextShow (ExplainDesc a) where
    showb (AlreadyKnown ri i cs) = "In " <> showb ri <> " " <> showb (i + 1) <> ": " <> showb (BS.toList cs) <> " are already known."
    showb (SinglePoss ri i d) = "In " <> showb ri <> " " <> showb (i + 1) <> ": cell can only take a single value, " <> showb d
    showb (SingleLoc ri i cs) = "Hidden Single in " <> showb ri <> " " <> showb (i + 1) <> ": " <> showb (BS.toList cs)
    showb (PointingDesc d srcs ri i locs) =
        "Pointing: "
            <> showb d
            <> " in "
            <> sources
            <> " can only go in "
            <> showb ri
            <> " "
            <> showb i
            <> ", so remove it from "
            <> showbListWith showLocB locs
      where
        sources
            | null srcs = "several regions"
            | otherwise = mconcat (intersperse " and " [showb s <> " " <> showb n | (s, n) <- srcs])
    showb (TupleDesc ri i locs cs) =
        "Found Tuple {cells="
            <> showbListWith (showLocB . toCellPos i . (+ 1) . fromEnum) (BS.toList locs)
            <> ", digits="
            <> showb (BS.toList cs)
            <> "}"
      where
        toCellPos major minor = (ri, major, minor) ^. re _majorMinor . _2

instance (TextShow a, Enum a, Bounded a) => Show (ExplainDesc a) where
    show = toString . showb

explainKnowns :: (Enum a, Bounded a, TextShow a) => RegionIndicator -> Int -> Union (CellSet a) -> [ExplainDesc a]
explainKnowns ri i (Union (CellSet cs))
    | cs /= BS.empty && cs /= completeDigitSet = [AlreadyKnown ri i cs]
    | otherwise = []
{-# INLINE explainKnowns #-}

updateFromKnowns :: (Enum a, VU.Unbox a) => Union (CellSet a) -> CellPos -> Cell a -> Cell a
updateFromKnowns (Union (CellSet !updates)) _ = _Possibly . _CellSet %~ (BS.\\ updates)
{-# INLINE updateFromKnowns #-}

without' :: (Num p, Boolean p) => p -> p -> p
without' x u = (x S..|. u) - u

knownsUpd :: Lane -> Lane -> Lane
knownsUpd u x = x `without'` keep (flipMask (isTagged x)) u
{-# INLINE knownsUpd #-}

maybeMarkKnown :: (VU.IsoUnbox a Word16) => Cell a -> Maybe a -> Cell a
maybeMarkKnown cell = const cell & outside _Just .~ mkKnown
{-# INLINE maybeMarkKnown #-}

updateFromNakedSingles ::
    (VU.Unbox a, Enum a, Bounded a, VU.IsoUnbox a Word16) => b -> CellPos -> Cell a -> Cell a
updateFromNakedSingles _ _ = whenSingletonPoss <**> maybeMarkKnown
  where
    isSingleton cs = BS.size cs == 1
    whenSingletonPoss = const Nothing & outside (_Possibly . _CellSet . filtered isSingleton) .~ BS.first
{-# INLINE updateFromNakedSingles #-}

nakedSinglesUpd :: Lane -> Lane -> Lane
nakedSinglesUpd _ x = x + keep (spread (nonZero (single x))) tag
{-# INLINE nakedSinglesUpd #-}

explainNakedSingles ::
    (Enum a, Bounded a, TextShow a, VU.Unbox a) =>
    RegionIndicator -> Int -> Union (CellSet a) -> [ExplainDesc a]
explainNakedSingles ri i ds = ds ^.. _Union . _CellSet . bsfolded . to (SinglePoss ri i)
{-# INLINE explainNakedSingles #-}

singlePossibility ::
    (VU.Unbox a, Enum a, Bounded a) => IndexedFold CellPos (CellPos, Cell a) (RegionIndicator -> Word8 -> Union (CellSet a))
singlePossibility = iconstantly $ ifolding (Identity . over _2 singlePoss)
  where
    singlePoss = Union . CellSet . BS.bitSetOf (_Possibly . _CellSet . filtered ((== 1) . BS.size) . bsfolded)
{-# INLINE singlePossibility #-}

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
    intersect = const Nothing & outside (_Possibly . _CellSet) .~ BS.first . BS.intersection cs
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

mkHiddenSinglesUpd :: Seen a -> Union (CellSet a)
mkHiddenSinglesUpd (Seen o t) = Union (CellSet (o BS.\\ t))
{-# INLINE mkHiddenSinglesUpd #-}

hiddenSinglesUpd :: Lane -> Lane -> Lane
hiddenSinglesUpd u x = keep hit (lowest + tag) + keep (flipMask hit) x
  where
    p = poss x
    i = p + u - (p S..|. u) -- p .&. u
    lowest = (i S..|. (i - one)) - (i - one) -- lowest set bit, or 0 if there is none
    hit = spread (nonZero i)
{-# INLINE hiddenSinglesUpd #-}

explainHiddenSingles ::
    RegionIndicator -> Int -> Union (CellSet a) -> [ExplainDesc a]
explainHiddenSingles ri i (Union (CellSet singles))
    | BS.null singles = []
    | otherwise = [SingleLoc ri i singles]
{-# INLINE explainHiddenSingles #-}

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
knowns = iconstantly $ ifolding (Identity . over _2 (Union . CellSet . BS.bitSetOf _Known))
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
    forall a. (BM.Bucketed a a, VU.IsoUnbox a Word16) => IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Seen a))
countedPoss = iconstantly $ ifolding @Identity (pure . over _2 seen)
  where
    seen cell = Seen (foldOf (_Possibly . _CellSet) cell) BS.empty
{-# INLINE countedPoss #-}

{- | a `Fold` producing a map for each `Cell` that tracks how many times a value has been marked as Known, across it's `Row`\/`Column`\/`Box`
this should never exceed 1!
-}
countedKnowns ::
    (BM.Bucketed a a, VU.IsoUnbox a Word16) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (BM.BitMap a (Sum Int))))
countedKnowns = iconstantly $ ifolding (Identity . over _2 (BM.bitMapInto (_Known . digitCounting)))
{-# INLINE countedKnowns #-}

type SummaryRecord m a = (Contradictions a, Union (CellSet a), m)

ortho :: RegionIndicator -> CellPos -> Union (CellSet Word8)
ortho ri loc = Union (CellSet (BS.singleton (fromIntegral minor)))
  where
    minor = (ri, loc) ^. _majorMinor . _3

ortho' :: (Enum a, Bounded a) => RegionIndicator -> CellPos -> BS.BitSet a
ortho' ri loc = (ri, loc) ^. _majorMinor . _3 . to (+ negate 1) . enumerated & BS.singleton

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
    (BM.Bucketed a a) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (BM.BitMap a (Union (CellSet Word8)))))
possibilitiesWithLoc = ifolding (\(loc, cell) -> Identity (loc, posses loc cell))
  where
    posses :: CellPos -> Cell a -> RegionIndicator -> Word8 -> Into MVU.MVector (BM.BitMap a (Union (CellSet Word8)))
    posses loc cell ri = const $ BM.bitMapInto (_Possibly . _CellSet . bsfolded . ito (,ortho ri loc)) cell
{-# INLINE possibilitiesWithLoc #-}

digitLocations ::
    forall a.
    (BM.Bucketed a a) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (BM.BitMap a (BS.BitSet a))))
digitLocations = ifolding \(loc, cell) -> Identity (loc, posses loc cell)
  where
    posses loc cell =
        let
            cs = foldOf (_Possibly . _CellSet) cell -- empty if known
            !fs = flags cs
        in
            \ri _ -> lanesInto (BitSetLanes (fs S..&. broadcast (BS.getBits (ortho' @a ri loc)))) cs
{-# INLINE digitLocations #-}

possibilities :: forall a. (Geometry a) => RowInto VU.MVector a (BM.BitMap a (BS.BitSet a))
possibilities = RowInto \g -> Into
    \(Regions (BM.MV_BitMap (MVU.MV_2 _ rb rk)) (BM.MV_BitMap (MVU.MV_2 _ cb ck)) (BM.MV_BitMap (MVU.MV_2 _ bb bk))) r -> do
        let
            !row = loadLane g r
            !x = poss row
            (n, h) = (size @a, boxH @a)
            (band, line) = r `quotRem` h
            at' i = BM.bucketCount * i
            unsolved ri i cs = BitSetLanes (keep (flipMask (isTagged cs)) (positions0 @a ri i))
        mergeAt (BM.buckets rb) (at' r) (BitSetLanes x)
        forM_ [0 .. h - 1] \k ->
            mergeAt (BM.buckets bb) (at' (band * h + k)) (BitSetLanes (onlyWhere (lineOf @a) line (cycleBox @a k x)))
        forM_ [0 .. n - 1] \c ->
            MVU.unsafeWrite (BM.buckets cb) (at' c + r) (foldOf (_Possibly . _CellSet) (g `VU.unsafeIndex` (r * n + c)))
        mergeRegions @a unsolved (Regions rk ck bk) r row
{-# INLINE possibilities #-}

contradictions ::
    (BM.Bucketed a a, VU.IsoUnbox a Word16, Ord a) =>
    IndexedFold CellPos (CellPos, Cell a) (AcrossRegion (Into MVU.MVector (Contradictions a)))
contradictions = ifolding @Identity (\(loc, cell) -> pure (loc, \ri _ -> mk loc cell ri)) <. appending
  where
    mk loc cell ri =
        Contradictions
            (if noFill cell then ortho ri loc else mempty)
            (foldOf (_Possibly . _CellSet) cell)
            (Seen (BS.bitSetOf _Known cell) BS.empty)
    noFill = is (_Possibly . _CellSet . filtered (== mempty))
{-# INLINE contradictions #-}

isEmpty :: Lane -> Lane
isEmpty cs = nonZero cs - one -- 0xFFFF where the cell is 0, otherwise 0
{-# INLINE isEmpty #-}

mkSeenLanes :: Lane -> Lanes (Seen a)
mkSeenLanes cs = SeenLanes (known cs) zero
{-# INLINE mkSeenLanes #-}

mkContraLanes ::
    forall a. (Geometry a) => RegionIndicator -> Int -> Lane -> Lanes (Contradictions a)
mkContraLanes ri r cs = ContraLanes (UnionLanes (keep (isEmpty cs) (positions @a ri r))) (BitSetLanes (poss cs)) (mkSeenLanes cs)
{-# INLINE mkContraLanes #-}

-- | track each `Digit` to see if it has been placed in a single region.
type Solved a = Union (CellSet a)

type Summary v m a =
    (RegionSummaries VU.Vector (Contradictions a), RegionSummaries v m)

type ValueConstraint a =
    ( VU.Unbox a
    , VU.IsoUnbox a Word16
    , Enum a
    , Bounded a
    , Ord a
    , TextShow a
    , Hashable a
    , NFData a
    , Geometry a
    )

{- | provides two summaries:
  1. a summary to check whether the grid is contradicted/solved
  2. the requested summary for the simplifier
-}
summarizeWithContradictions ::
    forall v a m s.
    (VG.Vector v m, IsoUnbox a Word16, BM.Bucketed a a, Monoid m, Ord a, Geometry a) =>
    Lens' s (VU.Vector (Cell a))
    -> RowInto (VG.Mutable v) a m
    -> s
    -> Summary v m a
summarizeWithContradictions l m = summaryOf @VU.Vector @v @a l (perRowAt mkContraLanes) m
{-# INLINE summarizeWithContradictions #-}

regionIndices :: forall a. (Enum a, Bounded a) => V.Vector Int
regionIndices = V.generate (valueCount @a) id

-- only for vectors made by `summaryOf`, which have 16 slots behind them even though they're 9 long
loadSlots :: (VU.IsoUnbox v Word16) => VU.Vector v -> Lane
loadSlots v = case unsafeCoerce v :: VP.Vector Word16 of
    VP.Vector (I# off) _ (ByteArray arr) -> indexByteArraySIMD# arr off
{-# INLINE loadSlots #-}

loadContras :: CellSummaries VU.Vector (Contradictions a) -> Lanes (Contradictions a)
loadContras (CellSummaries (V_Contradictions (VUB.V_3 _ es ps (V_Seen (VUB.V_2 _ os ts))))) =
    ContraLanes (UnionLanes (loadSlots es)) (BitSetLanes (loadSlots ps)) (SeenLanes (loadSlots os) (loadSlots ts))
{-# INLINE loadContras #-}

-- 0xFFFF in the lanes that are actual regions, 0 in lanes 9-15
realRegions :: forall a. (Geometry a) => Lane
realRegions = spread (nonZero (limit - S.min (laneNumber @a) limit))
  where
    limit = broadcast (fromIntegral (size @a))

anyRegion ::
    forall a.
    (Geometry a) =>
    (Lanes (Contradictions a) -> Lane) -> RegionSummaries VU.Vector (Contradictions a) -> Bool
anyRegion f (RegionSummaries rs cs bs) =
    horizontalMax (keep (realRegions @a) (f (loadContras rs) S..|. f (loadContras cs) S..|. f (loadContras bs))) /= 0
{-# INLINE anyRegion #-}

allDigits :: forall a. (Geometry a) => Lane
allDigits = broadcast (BS.getBits (completeDigitSet @a))
{-# INLINE allDigits #-}

hasContradiction, checkSolved :: forall a. (Geometry a) => RegionSummaries VU.Vector (Contradictions a) -> Bool
hasContradiction = anyRegion @a \(ContraLanes (UnionLanes e) (BitSetLanes p) (SeenLanes o t)) ->
    e S..|. t S..|. (allDigits @a `without'` (o S..|. p))
checkSolved = not . anyRegion @a \(ContraLanes _ _ (SeenLanes o _)) -> allDigits @a `without'` o
{-# INLINE hasContradiction #-}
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

{- | test across a single region for `Contradictions`, appending any that are discovered to the provided starting set of
already discovered `Contradictions`, describing them in the process.
-}
regionalContradictionsTest ::
    forall a.
    (Hashable a, BM.Bucketed a a) =>
    RegionIndicator
    -> HS.HashSet (ContradictionDesc Int a)
    -> Int
    -> Contradictions a
    -> HS.HashSet (ContradictionDesc Int a)
regionalContradictionsTest !ri !res !l (Contradictions !empt !poss' (Seen !once !twice)) = BS.foldl' (\r d -> HS.insert (CannotPlace d ri l) r) digitRepeated unplaceable
  where
    sel = _Union . _CellSet . bsfolded . from enumerated . to (ri,l + 1,) . from _majorMinor . _2
    !cellContras = foldlOf' sel (flip (HS.insert . NoFillForCell)) res empt
    !digitRepeated = BS.foldl' (\r d -> HS.insert (DigitRepeats d ri l) r) cellContras twice
    !unplaceable = completeDigitSet BS.\\ (once `BS.union` poss')
{-# SPECIALIZE regionalContradictionsTest @Digit #-}

{- | check all `Row`s, `Column`s, and `Box`es for `Contradictions`, providing descriptions for any that are found,
suitable for output.
-}
testForContradictions ::
    (Hashable a, BM.Bucketed a a, Geometry a) =>
    RegionSummaries VU.Vector (Contradictions a) -> HS.HashSet (ContradictionDesc Int a)
testForContradictions !summs
    | hasContradiction summs = describeContradictions summs
    | otherwise = HS.empty
{-# SPECIALIZE testForContradictions @Digit #-}

describeContradictions ::
    (Hashable a, Enum a, Bounded a, VU.Unbox a) =>
    RegionSummaries VU.Vector (Contradictions a) -> HS.HashSet (ContradictionDesc Int a)
describeContradictions !summs = mempty & testAcross Row . testAcross Column . testAcross Box -- the old body
  where
    testAcross !ri !e = VU.ifoldl' (regionalContradictionsTest ri) e (summs ^. ix ri . byRegion)
{-# NOINLINE describeContradictions #-}

{-# RULES
"unionWith/tipR" forall f t1. MS.unionWithKey f t1 MM.Nil = t1
"unionWith/tipL" forall f t1. MS.unionWithKey f MM.Nil t1 = t1
    #-}
