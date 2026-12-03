# [Day 2: Fulminating Farmland](https://adventofcode.com/2026/day/2)

The waypoints repeat in order `roygbv`,
which is equivalent to `oygbvr` with an initial `r`.
We associate an index with each character
and rewrite the input with those indices.
These indices are "reversed" because for part 2
we will sort the waypoints in this "reversed" order.

(The `C` pattern synonym [appears below](#c-pattern-synonym).)

```haskell
parse = BS.map \case
    C 'o' -> 5
    C 'y' -> 4
    C 'g' -> 3
    C 'b' -> 2
    C 'v' -> 1
    C 'r' -> 0
    C c -> error $ "invalid waypoint: " <> show c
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

We find the total distance.

```haskell
part1 bs = fst $ BS.foldl' f (0,start) bs where
    f (!n,a) b = (n + dist a b, b)
```

## Part 2

The longest distance is from a waypoint to itself.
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
cook :: BS.ByteString -> BS.ByteString
cook raw = parse $ BS.dropWhileEnd (isSpace . w2c) raw

forceResult :: NFData b => (a -> b) -> a -> b
forceResult f x = force (f x)

main :: IO ()
main = do
  !raw <- BS.getContents
  let !cooked = cook raw
  Weigh.mainWith $ do
    Weigh.wgroup "all" $ do
      Weigh.func "cooked" cook raw
      Weigh.func "part1" (forceResult part1) cooked
      Weigh.func "part2" (forceResult part2) cooked
```

## `C` pattern synonym

This bidirectional pattern synonym converts
between `Char` and `Word8`.

```haskell top:2
pattern C :: Char -> Word8
pattern C c <- (w2c -> c) where C c = c2w c

```
## Boilerplate

```haskell top
{-# LANGUAGE PatternSynonyms #-}

module Main where

import Control.DeepSeq (NFData,force)
import Data.ByteString (ByteString)
import Data.ByteString.Internal (c2w,w2c)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import qualified Weigh
```
