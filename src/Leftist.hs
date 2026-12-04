module Leftist where

type Rank = Int

data LeftistHeap a
  = Empty
  | Node !Rank a (LeftistHeap a) (LeftistHeap a)
  deriving (Show, Eq)

null :: LeftistHeap a -> Bool
null Empty = True
null _ = False

empty :: LeftistHeap a
empty = Empty

singleton :: a -> LeftistHeap a
singleton x = makeNode x Empty Empty

rank :: LeftistHeap a -> Rank
rank Empty          = 0
rank (Node r _ _ _) = r

makeNode :: a -> LeftistHeap a -> LeftistHeap a -> LeftistHeap a
makeNode x a b
  | rank a >= rank b = Node (rank b + 1) x a b
  | otherwise        = Node (rank a + 1) x b a

merge :: Ord a => LeftistHeap a -> LeftistHeap a -> LeftistHeap a
merge h Empty = h
merge Empty h = h
merge h1@(Node _ x a1 b1) h2@(Node _ y a2 b2)
  | x <= y    = makeNode x a1 (merge b1 h2)
  | otherwise = makeNode y a2 (merge h1 b2)

insert :: Ord a => a -> LeftistHeap a -> LeftistHeap a
insert x = merge (makeNode x Empty Empty)

findMin :: LeftistHeap a -> Maybe a
findMin Empty          = Nothing
findMin (Node _ x _ _) = Just x

deleteMin :: Ord a => LeftistHeap a -> LeftistHeap a
deleteMin Empty          = Empty
deleteMin (Node _ _ a b) = merge a b

minView :: Ord a => LeftistHeap a -> Maybe (a, LeftistHeap a)
minView Empty          = Nothing
minView (Node _ x a b) = Just (x, merge a b)
