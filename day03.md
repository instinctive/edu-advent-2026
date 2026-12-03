# [Day 3: Foggy Forest](https://adventofcode.com/2026/day/3)

```haskell
type Ary = Array Int ByteString
type Loc = (Int,Int)
type Info = (Int, Ary, [Loc])
parse :: ByteString -> Info
parse bs = (sz,ary,trees) where
    rows  = BS.split (C '\n') $ BS.dropWhileEnd (isSpace . w2c) bs
    sz    = length rows
    ary   = listArray (0, sz - 1) rows
    trees = [ (r,c) | r <- [0..sz-1], c <- [0..sz-1], atLoc ary (r,c) ]

atLoc :: Ary -> Loc -> Bool
atLoc ary (r,c) = case BS.index (ary!r) c of
    C '#' -> True
    C '.' -> False
    C c -> error $ "invalid forest: " <> show c
```

## Part 1

Iterate over the trees and find those that are the top left of a square.

```haskell
part1 info = length $ squares info

squares (sz,ary,trees) =
    [ ((t,l),(b,r))
    | (t,l):more <- tails trees
    , (_,r) <- filter ((==t).fst) more
    , let b = t + r - l
    , b < sz
    , atLoc ary (b, l)
    , atLoc ary (b, r)
    ]
```

## Main

```haskell
main = do
    bs <- BS.getContents
    let info = parse bs
    print $ part1 info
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
