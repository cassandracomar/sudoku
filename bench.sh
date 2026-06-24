#!/usr/bin/env sh

export sudoku_datadir=. 
exec dist-newstyle/build/x86_64-linux/ghc-9.14.1/sudoku-0.1.0.0/x/sudoku-bench/opt/build/sudoku-bench/sudoku-bench -L 60 -o bench-report.html
