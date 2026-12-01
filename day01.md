# [Day 1: Dusty Shed](https://adventofcode.com/2026/day/1)

```haskell
part1 ids = product
    . map fst
    . take 3
    . sortBy (comparing $ Down . snd)
    . M.assocs . M.fromListWith (+)
    $ map (,1) ids
```

```haskell top
module Main where

import qualified Data.Map.Strict as M

main = do
    ids <- getContents <&> map (read @Int) . lines
    print $ part1 ids
```
