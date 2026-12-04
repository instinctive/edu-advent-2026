# [Day 4: Perilous Pier](https://adventofcode.com/2026/day/4)

## Part1

```haskell
solve :: ByteString -> Int
solve bs
    | C8.null bs = 0
    | C8.null s  = 1
    | otherwise = match (C8.take 1 bs) bs
  where
    s = C8.dropWhile (=='?') bs

match w s
    | wlen > slen = error $ "can't solve: " <> show s
    | goOffset 0 w = wlen
    | otherwise = match (C8.snoc w '?') s
  where
    !wlen = C8.length w
    !slen = C8.length s

    goOffset o w
        | o >= slen = True
        | otherwise = goIndex 0 w
      where
        goIndex i w
            | j >= slen = True
            | i >= wlen = goOffset (o + wlen) w
            | otherwise = case (C8.index w i, C8.index s j) of
                (_,'?') -> goIndex (i+1) w
                ('?',b) -> goIndex (i+1) $ C8.take i w <> C8.cons b (C8.drop (i+1) w)
                (a,b) | a == b -> goIndex (i+1) w
                _ -> False
          where j = i + o
```

## Main

```haskell
main = do
    raw <- C8.getContents <&> C8.dropWhileEnd isSpace
    print $ sum $ solve <$> C8.lines raw
    print $ solve $ C8.filter (not.isSpace) raw
```

## Boilerplate

```haskell top
module Main where

import Advent

import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as C8
```
