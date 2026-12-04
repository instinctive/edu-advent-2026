# [Day 4: Perilous Pier](https://adventofcode.com/2026/day/4)

## Part1

```haskell
part1 :: ByteString -> Int
part1 bs
    | C8.null bs = 0
    | C8.null s  = 1
    | otherwise = match (C8.take 1 bs) bs
  where
    s = C8.dropWhile (=='?') bs

newtype Needle = Needle ByteString
instance Eq Needle where Needle a == Needle b = C8.length a == C8.length b
instance Ord Needle where compare (Needle a) (Needle b) = compare (C8.length a) (C8.length b)
instance Show Needle where show (Needle a) = show a

match w s =
    go (L.singleton $ Needle w)
  where
    !slen = C8.length s

    go cands | L.null cands = 0
    go (L.minView -> Just (Needle w, cands))
        | wlen > slen = 0 -- no answer
        | otherwise = goWord 0
      where

        !wlen = C8.length w

        goWord o | o >= slen = wlen
        goWord o = goOffset 0 where

            goOffset i
                | j >= slen = wlen
                | i >= wlen = goWord (o + wlen)
                | otherwise = case (C8.index w i, C8.index s j) of
                    (_,'?') -> goOffset (i+1)
                    ('?',b) -> go
                        $ L.insert (wset i b) 
                        $ L.insert wplusq cands
                    (a,b)
                        | a == b    -> goOffset (i+1)
                        | otherwise -> go $ L.insert wplusq cands
              where j = i+o

        wplusq   = Needle $ C8.snoc w '?'
        wset i c = Needle $ C8.take i w <> C8.cons c (C8.drop (i+1) w)
```

## Main

```haskell
main = do
    raw <- C8.getContents <&> C8.dropWhileEnd isSpace
    print $ sum $ part1 <$> C8.lines raw
    -- print $ part1 raw
```

## Boilerplate

```haskell top
module Main where

import Advent
import Leftist qualified as L

import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as C8
```
