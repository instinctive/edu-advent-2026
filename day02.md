# [Day 2: Fulminating Farmland](https://adventofcode.com/2026/day/2)

The waypoints repeat in order `roygbv`,
we associate an `Int` index with each character.

```haskell
idx :: Char -> Int
idx 'o' = 1
idx 'y' = 2
idx 'g' = 3
idx 'b' = 4
idx 'v' = 5
idx 'r' = 6
idx c = error $ "invalid waypoint: " <> show c
```

*Why not `'r' = 0`?*
Because in Part 2 we will be sorting these in reverse order,
and we always begin at waypoint `r`,
so `r` must be first in that (reversed) sort.

The distance computation only cares about relative ordering.

```haskell
dist (idx -> a) (idx -> b)
    | a < b     = b - a
    | otherwise = b - a + 6
```

## Part 1

For this part we need to find the total distance
along a path starting at `r`.

```haskell
part1 bs = fst $ BS.foldl' f (0,'r') bs where
    f (!n,a) b = (n + dist a b, b)
```

## Part 2

The longest distance, `6`, is from a waypoint to itself.
The next longest distance is from a waypoint to the *previous*
waypoint in the cyclic order. And so on.

Given *k* of the same waypoint *a*,
the total distance will be *6(k-1)*
plus the one-time distance to the next (different) waypoint.

So we can individually count each waypoint's self-routes,
and then add the distance for the very short path
of single waypoints in "descending order" from `r`.

```haskell
part2 bs = self + path where
    counts = BS.foldl' f M.empty bs where
        f !m c = M.insertWith (+) c 1 m
    self = 6 * sum (subtract 1 <$> M.elems counts)
    path = part1 $ BS.pack
        $ sortBy (comparing $ Down . idx)
        $ M.keys counts
```

## Main

```haskell
main = do
    bs <- BS.getContents <&> BS.dropWhileEnd isSpace
    print $ part1 bs
    print $ part2 bs
```

## Boilerplate

```haskell top
module Main where

import Control.Lens
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as M
```
