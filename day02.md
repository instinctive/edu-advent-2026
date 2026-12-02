# [Day 2: Fulminating Farmland](https://adventofcode.com/2026/day/2)

## Main

```haskell
idx 'o' = 1 :: Int
idx 'y' = 2
idx 'g' = 3
idx 'b' = 4
idx 'v' = 5
idx 'r' = 6
idx c = error $ "invalid waypoint: " <> show c

dist (idx -> a) (idx -> b)
    | a < b     = b - a
    | otherwise = b - a + 6

main = do
    bs <- BS.getContents
    -- Part 1
    print . snd
        $ BS.foldl' go ('r',0) bs
    -- Part 2
    let counts = count bs
    let total  = 6 * sum (map pred $ M.elems counts)
    print . (+total) . snd
        $ foldl' go ('r',0)
        $ sortBy (comparing $ Down . idx)
        $ M.keys counts
  where
    go (!a,!d) b
        | isSpace b = (a,d)
        | otherwise = (b, d + dist a b)
    count = BS.foldl' f M.empty where
        f !m c
            | isSpace c = m
            | otherwise = M.insertWith (+) c 1 m
```

## Boilerplate

```haskell top
module Main where

import Control.Lens
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as M
```
