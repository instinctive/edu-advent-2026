# [Day 1: Dusty Shed](https://adventofcode.com/2026/day/1)

Given a set of ids sorted in increasing order by count,
part one wants the product of the largest (last) three ids,
and part two wants the product of the smallest (first) three ids.

```haskell
part1 = product . take 3 . reverse
part2 = product . take 3
```

Use a map to sort the ids.

```haskell
sortids :: [Int] -> [Int]
sortids
    = map fst
    . sortBy (comparing snd)
    . M.assocs
    . M.fromListWith (+)
    . map (,1)
```

The solver puts the pieces together.

```haskell
solve :: ByteString -> (Int,Int)
solve bs = (part1 ids, part2 ids) where
    raw = readInts $ BS.lines bs
    ids = sortids raw
```

The `main` function.

```haskell
main = do
    bs <- BS.getContents
    let (part1,part2) = solve bs
    print part1
    print part2
```

## Utility functions

Read the `Int` represented by each bytestring.

```haskell top:1
readInts :: [ByteString] -> [Int]
readInts = mapMaybe (fmap fst . BS.readInt)
```

## Boilerplate

```haskell top
module Main where

import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as M
```
