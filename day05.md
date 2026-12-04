# [](https://adventofcode.com/2026/day/0)

## Main

```haskell
main = do
    bs <- BS.getContents
    let parsed = parse bs in do
        print $ part1 parsed
        -- print $ part2 parsed
```

## Boilerplate

```haskell top
module Main where

import Advent

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
```
