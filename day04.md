# [Day 4: Perilous Pier](https://adventofcode.com/2026/day/4)

We can safely drop any leading `?`s
as they only require starting a rotation of
the letters in the solution word.

```haskell
solve :: C8.ByteString -> Int
solve bs
    | C8.null bs = 0
    | C8.null s  = 1
    | otherwise = match (C8.take 1 bs) bs
  where
    s = C8.dropWhile (=='?') bs
```

The solution word `w` must begin with the starting letter.
We try successively longer solution words by adding a&nbsp;`?` to the end,
and take the first one that succeeds.

```haskell
match w s
    | wlen > slen = error $ "can't solve: " <> show s
    | goOffset 0 w = wlen
    | otherwise = match (C8.snoc w '?') s
  where
    !wlen = C8.length w
    !slen = C8.length s
```

We repeatedly match `w` to the string&nbsp;`s` at successive offsets&nbsp;`o`
equal to the length of&nbsp;`w`.
When the offset matches the length of&nbsp;`s` we have a solution.

```haskell
    goOffset o w
        | o >= slen = True
        | otherwise = goIndex 0 w
      where
```

Given an offset, we now compare `w` and&nbsp;`s` using index&nbsp;`i`.
If we've seen all of&nbsp;`s` we have a solution.
If we've seen all of&nbsp;`w` we move to the next offset.

```haskell
        goIndex i w
            | j >= slen = True
            | i >= wlen = goOffset (o + wlen) w
```

There are four possibilities:
- `s` is `?`: continue.
- `w` is `?`: set that character to the value in&nbsp;`s` and continue.
- `w` and `s` agree: continue.
- `w` and `s` are different: this solution has failed.

```haskell
            | otherwise = case (C8.index w i, C8.index s j) of
                (_,'?') -> goIndex (i+1) w
                ('?',b) -> goIndex (i+1) $ wset b
                (a,b) | a == b -> goIndex (i+1) w
                _ -> False
          where
            j = i + o
            wset b = C8.take i w <> C8.cons b (C8.drop (i+1) w)
```

## Main

For part1 we solve each line.
For part2 we remove the newlines and solve the whole input.

```haskell
main = do
    raw <- C8.getContents <&> C8.dropWhileEnd isSpace
    print $ sum $ solve <$> C8.lines raw
    print $ solve $ C8.filter (not.isSpace) raw
```

## Boilerplate

```haskell top
module Main where

import qualified Data.ByteString.Char8 as C8
```
