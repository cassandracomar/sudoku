{-# LANGUAGE MagicHash #-}
{-# LANGUAGE Strict #-}
{-# LANGUAGE UnboxedTuples #-}

-- | calculate region summaries by parallelizing across one lane for every cell in the region
module Sudoku.Lanes where

import Data.Primitive (ByteArray (..), MutableByteArray (MutableByteArray))
import Data.Simdy hiding (X16)
import Data.Simdy.Bits
import Data.Simdy.Internal.Class (MultiPrim (..))
import Data.Simdy.Internal.VL256 (X16 (..))
import Data.Simdy.Pack (packX16)
import GHC.Base (Int (I#), (+#))
import GHC.PrimOps (shuffleWord16X16#)
import GHC.ST (ST (..))
import GHC.Word (Word16)
import Sudoku.Cell (Cell, RegionIndicator (..), Vector (V_Cell))
import Sudoku.Grid (Geometry, boxH, boxW, size)
import Unsafe.Coerce (unsafeCoerce)

import Data.Bits qualified as Bits
import Data.Simdy.MinMax qualified as S
import Data.Vector.Primitive qualified as VP
import Data.Vector.Unboxed qualified as VU
import Data.Word16Set qualified as BS

type Lane = X16 Word16

type Vec s = VP.MVector s Word16

class (Semigroup (Lanes m)) => HasLanes m where
    data Lanes m
    mapLanes :: (Lane -> Lane) -> Lanes m -> Lanes m -- for dropLanes and the shuffles
    mergeAt :: VU.MVector s m -> Int -> Lanes m -> ST s ()

one, zero, tag :: Lane
one = broadcast 1
zero = broadcast 0
tag = broadcast 0x8000
{-# INLINE one #-}
{-# INLINE zero #-}
{-# INLINE tag #-}

nonZero, spread, clearLowest :: Lane -> Lane
nonZero x = S.min x one
spread x = zero - x
clearLowest x = x .&. (x - one)
{-# INLINE nonZero #-}
{-# INLINE spread #-}
{-# INLINE clearLowest #-}

loadLane :: forall a. (Geometry a) => VU.Vector (Cell a) -> Int -> Lane
loadLane (V_Cell (VP.Vector (I# off) _ (ByteArray arr))) r
    | start <= lastStart = at start
    | otherwise = dropLanes (16 - n) (at lastStart)
  where
    n = size @a
    start = r * n
    lastStart = n * n - 16 -- last place a full register fits
    at (I# i) = indexByteArraySIMD# arr (off +# i)
{-# INLINE loadLane #-}

readLane :: Vec s -> Int -> ST s Lane
readLane (VP.MVector (I# off) _ (MutableByteArray arr)) (I# i) = ST (readByteArraySIMD# arr (off +# i))
{-# INLINE readLane #-}

writeLane :: Vec s -> Int -> Lane -> ST s ()
writeLane (VP.MVector (I# off) _ (MutableByteArray arr)) (I# i) x =
    ST \s -> case writeByteArraySIMD# arr (off +# i) x s of s' -> (# s', () #)
{-# INLINE writeLane #-}

dropLanes :: Int -> Lane -> Lane
dropLanes n (MkWord16X16 v) = case broadcast 0 of
    MkWord16X16 z -> case n of
        1 -> MkWord16X16 (shuffleWord16X16# v z (# 1#, 2#, 3#, 4#, 5#, 6#, 7#, 8#, 9#, 10#, 11#, 12#, 13#, 14#, 15#, 16# #))
        2 -> MkWord16X16 (shuffleWord16X16# v z (# 2#, 3#, 4#, 5#, 6#, 7#, 8#, 9#, 10#, 11#, 12#, 13#, 14#, 15#, 16#, 17# #))
        3 -> MkWord16X16 (shuffleWord16X16# v z (# 3#, 4#, 5#, 6#, 7#, 8#, 9#, 10#, 11#, 12#, 13#, 14#, 15#, 16#, 17#, 18# #))
        6 -> MkWord16X16 (shuffleWord16X16# v z (# 6#, 7#, 8#, 9#, 10#, 11#, 12#, 13#, 14#, 15#, 16#, 17#, 18#, 19#, 20#, 21# #))
        7 ->
            MkWord16X16 (shuffleWord16X16# v z (# 7#, 8#, 9#, 10#, 11#, 12#, 13#, 14#, 15#, 16#, 17#, 18#, 19#, 20#, 21#, 22# #))
        _ -> error "dropLanes: unsupported distance"
{-# INLINE dropLanes #-}

-- sound as long as `v`'s vector is a newtype around a primitive Word16 vector
rawWords :: (VU.IsoUnbox v Word16) => VU.MVector s v -> VP.MVector s Word16
rawWords = unsafeCoerce
{-# INLINE rawWords #-}

foldBox, foldRow :: forall a m. (Geometry a, HasLanes m) => Lanes m -> Lanes m
foldBox x = case boxW @a of
    3 -> x <> mapLanes (dropLanes 1) x <> mapLanes (dropLanes 2) x
    _ -> error "foldBox: unsupported box width"
foldRow y = case boxH @a of -- y is foldBox's result
    3 -> y <> mapLanes (dropLanes w) y <> mapLanes (dropLanes (2 * w)) y
    _ -> error "foldRow: unsupported box height"
  where
    w = boxW @a
{-# INLINE foldBox #-}
{-# INLINE foldRow #-}

repeatFirst :: Lane -> Lane
repeatFirst (MkWord16X16 v) = case zero of
    MkWord16X16 z ->
        MkWord16X16
            ( shuffleWord16X16#
                v
                z
                (# 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0#, 0# #)
            )
{-# INLINE repeatFirst #-}

repeatBoxes :: forall a. (Geometry a) => Lane -> Lane
repeatBoxes (MkWord16X16 v) = case zero of
    MkWord16X16 z -> case (boxH @a, boxW @a) of
        (3, 3) ->
            MkWord16X16
                ( shuffleWord16X16#
                    v
                    z
                    (# 0#, 3#, 6#, 0#, 3#, 6#, 0#, 3#, 6#, 0#, 3#, 6#, 0#, 3#, 6#, 0# #)
                )
        _ -> error "repeatBoxes: unsupported box shape"
{-# INLINE repeatBoxes #-}

-- only for masks whose lanes are all 0 or 0xFFFF
keep :: Lane -> Lane -> Lane
keep mask x = S.min mask x
{-# INLINE keep #-}

flipMask :: Lane -> Lane
flipMask mask = broadcast 0xFFFF - mask
{-# INLINE flipMask #-}

isTagged, known, poss, single :: Lane -> Lane
isTagged x = spread (nonZero (S.max x (broadcast 0x7FFF) - broadcast 0x7FFF))
known x = keep t x - keep t tag where t = isTagged x
poss x = keep (flipMask (isTagged x)) x
single x = keep (flipMask (spread (nonZero (clearLowest p)))) p where p = poss x
{-# INLINE isTagged #-}
{-# INLINE known #-}
{-# INLINE poss #-}
{-# INLINE single #-}

onlyWhere :: Lane -> Int -> Lane -> Lane
onlyWhere labels k = keep (nonZero (labels - broadcast (fromIntegral k)) - one)
{-# INLINE onlyWhere #-}

laneNumber :: forall a. (Geometry a) => Lane
laneNumber = packX16 (0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15)
{-# INLINE laneNumber #-}

bandOf :: forall a. (Geometry a) => Lane
bandOf = packX16 (0, 0, 0, 1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5) -- for boxH = 3
{-# INLINE bandOf #-}

positions0 :: forall a. (Geometry a) => RegionIndicator -> Int -> Lane
positions0 Row _ = digitBits
positions0 Column r = broadcast (1 `Bits.unsafeShiftL` r)
positions0 Box r = inBoxRow * broadcast (1 `Bits.unsafeShiftL` (r `rem` boxH @a * boxW @a))
  where
    inBoxRow = case boxW @a of
        3 -> packX16 (1, 2, 4, 1, 2, 4, 1, 2, 4, 1, 2, 4, 1, 2, 4, 1)
        _ -> error "positions0: unsupported box width"
{-# INLINE positions0 #-}

-- the bit for each cell's position within its region, counting from 1 like `ortho` does
positions :: forall a. (Geometry a) => RegionIndicator -> Int -> Lane
positions ri r = let p = positions0 @a ri r in p + p
{-# INLINE positions #-}

-- lane d holds digit d's bit
digitBits :: Lane
digitBits = packX16 (1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 0)
{-# INLINE digitBits #-}

-- 0xFFFF in lane d if d is in the set
flags :: BS.BitSet a -> Lane
flags (BS.BitSet m) = spread (nonZero (broadcast m .&. digitBits))
{-# INLINE flags #-}

-- lane i holds the line of the box that position i is on. same as bandOf for 3x3, but not for other shapes
lineOf :: forall a. (Geometry a) => Lane
lineOf = case boxW @a of
    3 -> packX16 (0, 0, 0, 1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5)
    _ -> error "lineOf: unsupported box width"
{-# INLINE lineOf #-}

-- the row's cells in box k, cycled across the register
cycleBox :: forall a. (Geometry a) => Int -> Lane -> Lane
cycleBox k (MkWord16X16 v) = case (boxW @a, k) of
    (3, 0) -> MkWord16X16 (shuffleWord16X16# v v (# 0#, 1#, 2#, 0#, 1#, 2#, 0#, 1#, 2#, 0#, 1#, 2#, 0#, 1#, 2#, 0# #))
    (3, 1) -> MkWord16X16 (shuffleWord16X16# v v (# 3#, 4#, 5#, 3#, 4#, 5#, 3#, 4#, 5#, 3#, 4#, 5#, 3#, 4#, 5#, 3# #))
    (3, 2) -> MkWord16X16 (shuffleWord16X16# v v (# 6#, 7#, 8#, 6#, 7#, 8#, 6#, 7#, 8#, 6#, 7#, 8#, 6#, 7#, 8#, 6# #))
    _ -> error "cycleBox: unsupported box shape"
{-# INLINE cycleBox #-}

spreadBoxes :: forall a. (Geometry a) => Int -> Lane -> Lane
spreadBoxes band (MkWord16X16 v) = case (boxH @a, boxW @a, band) of
    (3, 3, 0) -> MkWord16X16 (shuffleWord16X16# v v (# 0#, 0#, 0#, 1#, 1#, 1#, 2#, 2#, 2#, 0#, 0#, 0#, 0#, 0#, 0#, 0# #))
    (3, 3, 1) -> MkWord16X16 (shuffleWord16X16# v v (# 3#, 3#, 3#, 4#, 4#, 4#, 5#, 5#, 5#, 0#, 0#, 0#, 0#, 0#, 0#, 0# #))
    (3, 3, 2) -> MkWord16X16 (shuffleWord16X16# v v (# 6#, 6#, 6#, 7#, 7#, 7#, 8#, 8#, 8#, 0#, 0#, 0#, 0#, 0#, 0#, 0# #))
    _ -> error "spreadBoxes: unsupported box shape"
{-# INLINE spreadBoxes #-}
