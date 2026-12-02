# [Day 2: Fulminating Farmland](https://adventofcode.com/2026/day/2)

## Main

```haskell
idx 'r' = 0 :: Int
idx 'o' = 1
idx 'y' = 2
idx 'g' = 3
idx 'b' = 4
idx 'v' = 5
idx c = error $ "invalid waypoint: " <> show c

dist (idx -> a) (idx -> b)
    | a < b     = b - a
    | otherwise = b - a + 6

main = do
    bs <- BS.getContents
    print $ BS.foldl' go ('r',0) bs
  where
    go (!a,!d) b
        | isSpace b = (a,d)
        | otherwise = (b, d + dist a b)
```

## Boilerplate

```haskell top
module Main where

import Control.Lens
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as M
```
