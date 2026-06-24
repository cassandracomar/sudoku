{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-dodgy-imports -Wno-unused-imports -Wno-dodgy-exports #-}

module Sudoku (
    module Sudoku.Cell,
    module Sudoku.Grid,
    module Sudoku.Backtracking,
    module Sudoku.Tuples,
    module Sudoku.Summaries,
    module Sudoku.Simplifiers,
    module Sudoku.Solver,
    module BM,
    module BS,
    module Data.Utils,
    module Control.Lens,
    module Control.Monad,
    module Control.Applicative,
    module TBS,
    module T,
    module VU,
    module VG,
    module V,
    module Data.Vector.Generic.Lens,
    module Data.Functor,
    module Data.Default,
    Word16,
    Word8,
    coerce,
) where

import Control.Applicative
import Control.Lens
import Control.Monad
import Data.Default
import Data.Functor
import Data.Utils
import Data.Vector.Generic.Lens
import Data.Word (Word16, Word8)
import GHC.Exts (coerce)
import Sudoku.Backtracking
import Sudoku.Cell
import Sudoku.Grid hiding (columns)
import Sudoku.Simplifiers
import Sudoku.Solver
import Sudoku.Summaries
import Sudoku.Tuples

import Data.BitMap qualified as BM
import Data.ByteString qualified as TBS
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Generic qualified as VG
import Data.Vector.Unboxed qualified as VU
import Data.Word16Set qualified as BS
