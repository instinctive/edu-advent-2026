# [Day 1: Dusty Shed](https://adventofcode.com/2026/day/1)

Given a set of ids sorted in increasing order by count,
part one wants the product of the largest (last) three ids,
and part two wants the product of the smallest (first) three ids.

```haskell
part1 = product . take 3 . reverse
part2 = product . take 3
```haskell

## Sort ids by count

```haskell
sortids
    = map fst
    . sortBy (comparing snd)
    . M.assocs
    . M.fromListWith (+)
    . map (,1)
```

## Read `stdin` and write the solution to `stdout`

```haskell
main = do
    ids <- getContents <&> map (read @Int) . lines
    let sorted = sortids ids
    print $ part1 sorted
    print $ part2 sorted
```

## Boilerplate

```haskell top
module Main where

import qualified Data.Map.Strict as M
```
