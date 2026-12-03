# [Day 3: Foggy Forest](https://adventofcode.com/2026/day/3)

We'll represent the forest as an array of bytestring rows,
locations in the forest as a pair of integers,
the trees as a list of locations,
and pass all the forest info as an implicit parameter.

```haskell
type Ary  = Array Int ByteString
type Loc  = (Int,Int)
data Info = Info { _sz :: Int, _ary :: Ary, _trees :: [Loc] }

type INFO = (?info :: Info)
```

Parse the input bytestring into the forest info.

```haskell
parse :: ByteString -> Info
parse bs = info where
    info  = Info sz ary trees
    rows  = BS.split (C '\n') $ BS.dropWhileEnd (isSpace . w2c) bs
    sz    = length rows
    ary   = listArray (0, sz - 1) rows
    trees = [ (r,c) | r <- [0..sz-1], c <- [0..sz-1], isTree' ary r c ]
```

Check for a tree at the given location.

```haskell
isTree' ary r c = case BS.index (ary!r) c of
    C '#' -> True
    C '.' -> False
    C c -> error $ "invalid forest: " <> show c

isTree :: INFO => Loc -> Bool
isTree (r,c) 
    | r < 0 || r >= sz || c < 0 || c >= sz = False
    | otherwise = isTree' ary r c
  where Info sz ary _ = ?info
```

## Part 1

Iterate over the trees and find those that are the top left of a square.

```haskell
part1 :: INFO => Int
part1 = sum
    [ 1
    | (t,l):more <- tails (_trees ?info)
    , (_,r) <- filter ((==t).fst) more
    , let b = t + r - l
    , isTree (b,l) && isTree (b,r)
    ]
```

## Part 2

Iterate over the trees and find those that are the top left of a square.
The square need not be grid aligned.

```haskell
part2 :: INFO => Int
part2 = sum
    [ 1
    | (t,l):more <- tails (_trees ?info)
    , (b,r) <- more
    , let dr = b - t
    , let dc = r - l
    , dr < abs dc || (l < r && dr == dc)
    , case compare l r of
        EQ -> False
        LT ->
            isTree (t + dc, l - dr) &&
            isTree (b + dc, r - dr)
        GT ->
            isTree (t - dc, l + dr) &&
            isTree (b - dc, r + dr)
    ]
```

## Main

```haskell
main = do
    bs <- BS.getContents
    let ?info = parse bs in do
        print part1
        print part2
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
{-# LANGUAGE ImplicitParams  #-}
{-# LANGUAGE PatternSynonyms #-}

module Main where

import Data.ByteString (ByteString)
import Data.ByteString.Internal (c2w,w2c)
import qualified Data.ByteString as BS
import Data.Array
```
