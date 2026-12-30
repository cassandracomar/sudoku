{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE Strict #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Data.BitMap where

import Control.DeepSeq (NFData)
import Control.Lens (
    Index,
    IndexedFold,
    IxValue,
    Ixed (..),
    foldMapOf,
    foldlMOf,
    ifoldlMOf,
    ifoldring,
    iforOf_,
    lens,
    makeLenses,
    makePrisms,
    view,
 )
import Control.Monad (foldM)
import Control.Monad.ST (runST)
import Data.Coerce (coerce)
import Data.Finite
import Data.Functor (($>))
import Data.Kind (Constraint, Type)
import Data.Monoid (Sum (..))
import Data.Ord.Singletons (SOrd)
import Data.Proxy (Proxy (..))
import Data.Singletons.Base.Enum (SEnum (sFromEnum))
import Data.Utils (Into (..), (>>>>))
import Data.Vector.Unboxed (As, IsoUnbox (..), MVector (MV_2))
import Data.Word (Word16)
import GHC.Generics (Generic)
import GHC.TypeLits (Nat, type (+), type (<=))
import GHC.TypeLits.Singletons
import Prelude.Singletons (PEnum (FromEnum), SBounded, SingKind (Demote), data FromSing)
import TextShow (TextShow (showbList, showbPrec), showbParen)
import Unsafe.Coerce (unsafeCoerce)
import Prelude hiding (foldl, foldl', foldr, lookup)

import Data.Vector.Generic qualified as VG
import Data.Vector.Generic.Mutable qualified as MVG
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as MVU
import Data.Vector.Unboxed.Mutable.Sized qualified as MVSU
import Data.Vector.Unboxed.Sized qualified as VSU
import Data.Word16Set qualified as BS
import GHC.Exts qualified as Exts

{- | the number of buckets in every map, whatever the key type. `BS.BitSet` is 16 bits wide so there can't be more keys than this,
and a map of `Word16`-sized values is then exactly one 256-bit register. new maps start with every bucket zeroed, but `ifilter` only drops keys and leaves
their old values behind.
-}
type Buckets :: Nat
type Buckets = 16

bucketCount :: Int
bucketCount = fromIntegral (natVal (Proxy @Buckets))
{-# INLINE bucketCount #-}

-- | the number of buckets that can actually have a key. `toEnum` isn't safe to call on the buckets past this.
keyCount :: forall k. (Enum k, Bounded k) => Int
keyCount = fromEnum (maxBound @k) + 1
{-# INLINE keyCount #-}

type Bucketed k v = (VU.Unbox v, Enum k, Bounded k)

-- | a fixed size map stored as an unboxed vector.
data BitMap (k :: Type) (v :: Type) where
    BitMap ::
        -- we'd love to pack the KnownNat/other proofs in with this type but it imposes a severe runtime penalty.
        -- this is because the GADT stores such proofs as dictionaries that need to be made available at runtime
        -- and it creates dynamic lookups for functions that would otherwise be known statically.
        { _bitMap :: !(VSU.Vector Buckets v)
        -- ^ buckets in the fixed size map
        , _keySet :: {-# UNPACK #-} !(BS.BitSet k)
        -- ^ keys pointing to filled buckets in the fixed size map
        }
        -> BitMap k v
    deriving (Generic)

instance NFData (BitMap k v)

makePrisms ''BitMap
makeLenses ''BitMap

instance (Eq v, Bucketed k v) => Eq (BitMap k v) where
    bm1@(BitMap _ ks1) == bm2@(BitMap _ ks2) = ks1 == ks2 && BS.foldr (\k rest -> bm1 ! k == bm2 ! k && rest) True ks1

instance (Ord v, Bucketed k v) => Ord (BitMap k v) where
    (BitMap bm1 ks1) `compare` (BitMap bm2 ks2) = foldMapOf BS.bsfolded comp (ks1 `BS.union` ks2)
      where
        comp k = case (BS.member k ks1, BS.member k ks2) of
            (True, True) -> VSU.unsafeIndex bm1 (fromEnum k) `compare` VSU.unsafeIndex bm2 (fromEnum k)
            (True, False) -> GT
            (False, True) -> LT
            (False, False) -> EQ

instance (Show k, Show v, Bucketed k v) => Show (BitMap k v) where
    showsPrec p bm = showParen (p > 10) $ showString "fromList " . shows (toList bm)

instance (TextShow k, TextShow v, Bucketed k v) => TextShow (BitMap k v) where
    showbPrec p bm = showbParen (p > 10) $ "fromList " <> showbList (toList bm)

instance (Monoid v, Bucketed k v) => Semigroup (BitMap k v) where
    (<>) = mergeWith (<>)

instance (Monoid v, Bucketed k v) => Monoid (BitMap k v) where
    mempty = empty

instance VU.IsoUnbox (BitMap k v) (VSU.Vector Buckets v, BS.BitSet k) where
    toURepr (BitMap bm ks) = (bm, ks)
    {-# INLINE toURepr #-}
    fromURepr (bm, ks) = BitMap bm ks
    {-# INLINE fromURepr #-}

newtype instance VU.MVector s (BitMap k v) = MV_BitMap (VU.MVector s (VSU.Vector Buckets v, BS.BitSet k))

newtype instance VU.Vector (BitMap k v) = V_BitMap (VU.Vector (VSU.Vector Buckets v, BS.BitSet k))

deriving via
    (BitMap k v `As` (VSU.Vector Buckets v, BS.BitSet k))
    instance
        (Bucketed k v) => MVG.MVector MVU.MVector (BitMap k v)

deriving via
    (BitMap k v `As` (VSU.Vector Buckets v, BS.BitSet k))
    instance
        (Bucketed k v) => VG.Vector VU.Vector (BitMap k v)

instance (Bucketed k v) => VU.Unbox (BitMap k v)

newtype Magic c r = Magic ((c) => r)

unsafeWithDict :: forall (c :: Constraint) r. ((c) => r) -> r
unsafeWithDict r =
    let coerced_ = unsafeCoerce (Magic r :: Magic c r) :: () -> r
    in coerced_ ()
{-# INLINE unsafeWithDict #-}

type BoundedAbove s (k :: s) = FromEnum k + 1 <= Buckets

-- just calls unsafeWithDict directly to avoid runtime overhead. this is safe for normal enums where min/max bounds are set properly, but we skip the bounds check.
sBoundedAbove :: forall s (k :: s) r. (SEnum s, SBounded s, SOrd s) => Sing k -> ((BoundedAbove s k) => r) -> r
sBoundedAbove _ r = unsafeWithDict @(BoundedAbove s k) r
{-# INLINE sBoundedAbove #-}

enumToFinite ::
    forall k.
    (SingKind k, SEnum k, SBounded k, SOrd k) =>
    Demote k -> Finite Buckets
enumToFinite (FromSing k) = withKnownNat d $ sBoundedAbove k (natToFinite (sFromEnum d))
  where
    d = sFromEnum k
{-# INLINE enumToFinite #-}

toKey ::
    forall k.
    (SingKind k, SEnum k, SBounded k, SOrd k) =>
    Demote k -> Finite Buckets
toKey k = enumToFinite k

-- MV_Sized isn't exported, but it is a newtype, so this is sound
buckets :: VU.MVector s (VSU.Vector n v) -> VU.MVector s v
buckets = unsafeCoerce

-- | append an `IndexedFold` monoidally into an `VU.MVector` of `BitMap`s
bitMapInto ::
    forall k v s.
    (Bucketed k v, Semigroup v) =>
    IndexedFold k s v -> s -> Into VU.MVector (BitMap k v)
bitMapInto l s = Into \(MV_BitMap (MV_2 _ bs ks)) i ->
    iforOf_ l s \k x -> do
        let j = i * bucketCount + fromEnum k
        seen <- MVU.unsafeRead ks i
        if BS.member k seen
            then MVU.unsafeModify (buckets bs) (<> x) j
            else do
                MVU.unsafeWrite (buckets bs) j x
                MVU.unsafeWrite ks i (BS.insert k seen)

{-# INLINE [4] insertWith #-}
insertWith :: forall k v. (Bucketed k v) => (v -> v -> v) -> k -> v -> BitMap k v -> BitMap k v
insertWith f k v (BitMap bm ks) = BitMap bm' (BS.insert k ks)
  where
    bm' = runST do
        b <- VSU.thaw bm
        MVSU.unsafeWrite b (fromEnum k) merged
        VSU.unsafeFreeze b
    merged :: v
    merged
        | BS.member k ks = (bm `VSU.unsafeIndex` fromEnum k) `f` v
        | otherwise = v

{-# INLINE [4] insert #-}
insert :: forall k v. (Monoid v, Bucketed k v) => k -> v -> BitMap k v -> BitMap k v
insert = insertWith (<>)

{-# INLINE upsert #-}
upsert :: forall k v. (Bucketed k v) => k -> v -> BitMap k v -> BitMap k v
upsert = insertWith (const id)

{-# RULES
"insertWithRepeated" forall f k v1 v2 bm. insertWith f k v1 (insertWith f k v2 bm) = insertWith f k (v2 `f` v1) bm
"insertWithMempty2" forall k bm. insertWith (<>) k mempty bm = bm
    #-}

{-# INLINE insertAllWith #-}
insertAllWith :: forall k v. (Bucketed k v) => (v -> v -> v) -> BitMap k v -> [(k, v)] -> BitMap k v
insertAllWith f (BitMap bm ks) vs = runST do
    b <- VSU.thaw bm
    ks' <- foldM (ins b) ks vs
    BitMap <$> VSU.unsafeFreeze b <*> pure ks'
  where
    ins b seen (k, v) = do
        let i = fromEnum k
        if BS.member k seen
            then MVSU.unsafeModify b (`f` v) i
            else MVSU.unsafeWrite b i v
        pure (BS.insert k seen)

{-# INLINE lookup #-}
lookup :: forall k v. (Bucketed k v) => k -> BitMap k v -> Maybe v
lookup k bm@(BitMap _ ks)
    | BS.member k ks = Just (bm ! k)
    | otherwise = Nothing

-- | unsafe lookup function that reads the bucket for the given key without checking for validity. missing keys read whatever is in the bucket.
{-# INLINE (!) #-}
(!) :: forall k v. (Bucketed k v) => BitMap k v -> k -> v
(BitMap bm _) ! k = bm `VSU.unsafeIndex` fromEnum k

{-# INLINE (!?) #-}
(!?) :: forall k v. (Bucketed k v) => BitMap k v -> k -> Maybe v
(!?) = flip lookup

empty :: forall k v. (Bucketed k v) => BitMap k v
empty = BitMap (runST $ MVSU.new @Buckets @_ @v >>= VSU.unsafeFreeze) BS.empty

{-# INLINE singleton #-}
singleton :: forall k v. (Bucketed k v) => k -> v -> BitMap k v
singleton k v = insertWith (const id) k v empty

{-# INLINE mergeWith #-}
mergeWith :: forall k v. (Bucketed k v) => (v -> v -> v) -> BitMap k v -> BitMap k v -> BitMap k v
mergeWith f = mergeWithKey (const f)

{-# INLINE mergeWithKey #-}
mergeWithKey :: forall k v. (Bucketed k v) => (k -> v -> v -> v) -> BitMap k v -> BitMap k v -> BitMap k v
mergeWithKey f bm1@(BitMap !b !ks1) bm2@(BitMap !b' !ks2)
    | BS.null ks1 = BitMap b' ks2
    | BS.null ks2 = BitMap b ks1
    | otherwise = BitMap bs ksMerged
  where
    ksMerged = ks1 `BS.union` ks2
    bs = runST $ MVSU.new >>= flip (foldlMOf BS.bsfolded write) ksMerged >>= VSU.unsafeFreeze
    mergedRead k = case (bm1 !? k, bm2 !? k) of
        (Just v, Just v') -> Just $ f k v v'
        (Just v, _) -> Just v
        (_, Just v') -> Just v'
        _ -> Nothing
    write bb k = case mergedRead k of
        Just v -> MVSU.unsafeWrite bb (fromEnum k) v $> bb
        Nothing -> pure bb

{- | Reduce this bit map by applying a binary function to all elements,
using the given starting value.
-}
{-# INLINE foldr #-}
foldr :: forall k v b. (Bucketed k v) => (v -> b -> b) -> b -> BitMap k v -> b
foldr = ifoldr . const

{- | Reduce this bit map by applying a binary function to all elements,
using the given starting value. this version is strict in the accumulator
and associates to the left. it's also tail-recursive.
-}
{-# INLINE foldl' #-}
foldl' :: forall k v b. (Bucketed k v) => (b -> v -> b) -> b -> BitMap k v -> b
foldl' = ifoldl' . const

{- | Reduce this bit map by applying an indexed function to all elements,
using the given starting value.
-}
{-# INLINE ifoldr #-}
ifoldr :: forall k v b. (Bucketed k v) => (k -> v -> b -> b) -> b -> BitMap k v -> b
ifoldr f z (BitMap bs ks)
    | BS.null ks = z
    | otherwise = go (keyCount @k) 0
  where
    go 0 !_ = z
    go !n !i
        | BS.member (toEnum i) ks = f (toEnum i) (bs `VSU.unsafeIndex` i) $ go (pred n) (succ i)
        | otherwise = go (pred n) (succ i)

{- | Reduce this bit map by applying an indexed function to all elements,
using the given starting value. this version is strict in the accumulator
and associates to the left. it's also tail-recursive.
-}
{-# INLINE ifoldl' #-}
ifoldl' :: forall k v b. (Bucketed k v) => (k -> b -> v -> b) -> b -> BitMap k v -> b
ifoldl' f z (BitMap bs ks)
    | BS.null ks = z
    | otherwise = go z (keyCount @k) 0
  where
    merge !i !acc
        | BS.member (toEnum i) ks = f (toEnum i) acc $! bs `VSU.unsafeIndex` i
        | otherwise = acc
    go !acc 0 _ = acc
    go !acc !n !i = go (merge i acc) (pred n) (succ i)

{-# INLINE ifoldMap' #-}
ifoldMap' ::
    forall k v b. (Monoid b, Bucketed k v) => (k -> v -> b) -> BitMap k v -> b
ifoldMap' f = ifoldl' (flip . (f >>>> (<>))) mempty

{-# INLINE ifoldMap #-}
ifoldMap :: forall k v b. (Monoid b, Bucketed k v) => (k -> v -> b) -> BitMap k v -> b
ifoldMap f = ifoldr (f >>>> (<>)) mempty

{-# INLINE foldMap #-}
foldMap :: forall k v b. (Monoid b, Bucketed k v) => (v -> b) -> BitMap k v -> b
foldMap f = ifoldMap (const f)

{-# INLINE foldMap' #-}
foldMap' :: forall k v b. (Monoid b, Bucketed k v) => (v -> b) -> BitMap k v -> b
foldMap' f = ifoldMap' (const f)

--  we use the tail-recursive `ifoldl'` here because it's much, much faster for the map type
{-# INLINE bitMapping #-}
bitMapping :: forall k v. (Bucketed k v) => IndexedFold k (BitMap k v) v
bitMapping = ifoldring (\f -> ifoldl' (flip . f))

{-# INLINE bitMapOf #-}
bitMapOf :: forall k v s. (Bucketed k v) => IndexedFold k s v -> s -> BitMap k v
bitMapOf l s = runST do
    b <- MVSU.new
    (ks, b') <- ifoldlMOf l write (BS.empty, b) s
    BitMap <$> VSU.unsafeFreeze b' <*> pure ks
  where
    write k (ks, b) v = MVSU.unsafeWrite b (fromEnum k) v $> (BS.insert k ks, b)

{-# INLINE toList #-}
toList :: forall k v. (Bucketed k v) => BitMap k v -> [(k, v)]
toList bm = Exts.build (\k z -> ifoldr (curry k) z bm)

{-# INLINE fromList #-}
fromList :: forall k v. (Monoid v, Bucketed k v) => [(k, v)] -> BitMap k v
fromList = insertAllWith (<>) empty

{-# INLINE keys #-}
keys :: forall k v. BitMap k v -> BS.BitSet k
keys = view keySet

{-# INLINE null #-}
null :: forall k v. BitMap k v -> Bool
null (BitMap _ ks) = BS.null ks

{-# INLINE ifilter #-}
ifilter :: forall k v. (Bucketed k v) => (k -> v -> Bool) -> BitMap k v -> BitMap k v
ifilter p bm@(BitMap bb ks)
    | BS.null ks = BitMap bb ks
    | otherwise = BitMap bb ksFinal
  where
    maybeIns k ks' v = if p k v then BS.insert k ks' else ks'
    ksFinal = ifoldl' maybeIns BS.empty bm

{-# INLINE filter #-}
filter :: forall k v. (Bucketed k v) => (v -> Bool) -> BitMap k v -> BitMap k v
filter p = ifilter (const p)

type instance IxValue (BitMap k v) = v

type instance Index (BitMap k v) = k

instance (Bucketed k v) => Ixed (BitMap k v) where
    {-# INLINE ix #-}
    ix k = lens (! k) (flip (upsert k))

instance VU.IsoUnbox (Sum Word16) Word16 where
    toURepr = coerce
    fromURepr = coerce
