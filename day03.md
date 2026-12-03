# [Day 3: Foggy Forest](https://adventofcode.com/2026/day/3)

```haskell
type Ary = Array Int ByteString
type Loc = (Int,Int)
type Info = (Int, Ary, [Loc])
parse :: ByteString -> Info
parse bs = info where
    info  = (sz,ary,trees)
    rows  = BS.split (C '\n') $ BS.dropWhileEnd (isSpace . w2c) bs
    sz    = length rows
    ary   = listArray (0, sz - 1) rows
    trees = [ (r,c) | r <- [0..sz-1], c <- [0..sz-1], atLoc info (r,c) ]

atLoc :: Info -> Loc -> Bool
atLoc (sz,ary,_) (r,c) 
    | r < 0 || r >= sz || c < 0 || c >= sz = False
    | otherwise = case BS.index (ary!r) c of
        C '#' -> True
        C '.' -> False
        C c -> error $ "invalid forest: " <> show c
```

## Part 1

Iterate over the trees and find those that are the top left of a square.

```haskell
part1 info = length $ gridsqs info

gridsqs info@(sz,ary,trees) =
    [ ((t,l),(b,r))
    | (t,l):more <- tails trees
    , (_,r) <- filter ((==t).fst) more
    , let b = t + r - l
    , atLoc info (b, l) && atLoc info (b, r)
    ]
```

## Part 2

Iterate over the trees and find those that are the top left of a square.
The square need not be grid aligned.

```haskell
part2 info = length $ allsqs info

allsqs info@(sz,ary,trees) =
    [ ((t,l),(b,r))
    | (t,l):more <- tails trees
    , (b,r) <- more
    , let dr = b - t
    , let dc = r - l
    , dr < abs dc || (l < r && dr == dc)
    , case compare l r of
        EQ -> False
        LT ->
            atLoc info (t + dc, l - dr) &&
            atLoc info (b + dc, r - dr)
        GT ->
            atLoc info (t - dc, l + dr) &&
            atLoc info (b - dc, r + dr)
    ]
```

## Main

```haskell
main = do
    bs <- BS.getContents
    let info = parse bs
    print $ part1 info
    print $ part2 info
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

import Data.ByteString (ByteString)
import Data.ByteString.Internal (c2w,w2c)
import qualified Data.ByteString as BS
-- import qualified Data.Map.Strict as M
import Data.Array
```
