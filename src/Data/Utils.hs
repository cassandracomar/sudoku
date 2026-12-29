module Data.Utils where

import Control.Monad.ST

import Data.Vector.Generic.Mutable qualified as MVG

{- | flipped double composition. applies the one-argument function on the right to the result of the two-argument function
on the left after both arguments are applied to the function on the left.

i.e.

```haskell
  f >>>> g = \\x y -> g (f x y)
```
-}
(>>>>) :: (a1 -> a2 -> b) -> (b -> c) -> a1 -> a2 -> c
(>>>>) = flip $ (.) . (.)
{-# INLINE (>>>>) #-}

infixr 1 >>>>

newtype Into mv m = Into {runInto :: forall s. mv s m -> Int -> ST s ()}

instance Semigroup (Into mv m) where
    Into f <> Into g = Into \v i -> f v i *> g v i

instance Monoid (Into mv m) where
    mempty = Into \_ _ -> pure ()

-- fallback for word-sized or boxed summaries
append :: (MVG.MVector mv m, Semigroup m) => m -> Into mv m
append m = Into \v i -> MVG.unsafeModify v (<> m) i
