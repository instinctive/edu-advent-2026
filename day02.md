# [Day 2: Fulminating Farmland](https://adventofcode.com/2026/day/2)

The waypoints repeat in order `roygbv`,
which is equivalent to `oygbvr` with an initial `r`.
We associate an index with each character
and rewrite the input with those indices.

These indices are "reversed" because for part 2
we will sort the waypoints in this "reversed" order.

```haskell
parse = BS.map f where
    f w | w == c2w 'o' = 5
        | w == c2w 'y' = 4
        | w == c2w 'g' = 3
        | w == c2w 'b' = 2
        | w == c2w 'v' = 1
        | w == c2w 'r' = 0
        | otherwise = error $ "invalid waypoint: " <> show (w2c w)
```

The starting waypoint is `r`, which has index `0`.

```haskell
start = 0 :: Word8
```

The distance computation only cares about relative ordering.
Note that the distance from *a* to *b* is *a-b*
because of the "reversed" indices.

```haskell
dist :: Word8 -> Word8 -> Int
dist (fromIntegral -> a) (fromIntegral -> b)
    | a > b     = a - b
    | otherwise = a - b + 6
```

## Part 1

For this part we need to find the total distance.

```haskell
part1 bs = fst $ BS.foldl' f (0,start) bs where
    f (!n,a) b = (n + dist a b, b)
```

## Part 2

The longest distance, `6`, is from a waypoint to itself.
The next longest distance is from a waypoint to the *previous*
waypoint in the cyclic order. And so on.

So we can find the longest distance by sorting
the waypoints, beginning with `r` and moving "backwards"
through the list. Hence the "reversed" indices above.

```haskell
part2 bs = part1 $ BS.sort bs
```

## Main

```haskell
main = do
    bs <- BS.getContents <&> parse . BS.dropWhileEnd (isSpace . w2c)
    print $ part1 bs
    print $ part2 bs
```

## Boilerplate

```haskell top
module Main where

import Control.Lens
import Data.ByteString (ByteString)
import Data.ByteString.Internal (c2w,w2c)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
```
