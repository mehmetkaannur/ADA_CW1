module Heap (Heap, rankHeap, mergeHeap, module PQueue) where

import PQueue
import Util

data Heap a = Heap (a -> a -> Ordering) (Tree a)
data Tree a = Nil | Node Int (Tree a) a (Tree a)

rankTree :: Tree a -> Int
rankTree Nil            = 0
rankTree (Node h l x r) = h

rankHeap :: Heap a -> Int
rankHeap (Heap _ t) = rankTree t

node :: Tree a -> a -> Tree a -> Tree a
node l x r
  | hl < hr   = Node (hl + 1) r x l
  | otherwise = Node (hr + 1) l x r
 where
  hl = rankTree l
  hr = rankTree r

mergeHeap :: Heap a -> Heap a -> Heap a
mergeHeap (Heap cmp l) (Heap _ r) = Heap cmp (mergeTree cmp l r)

mergeTree :: (a -> a -> Ordering) -> Tree a -> Tree a -> Tree a
mergeTree cmp Nil r = r
mergeTree cmp l Nil = l
mergeTree cmp l@(Node _ l1 x1 r1) r@(Node _ l2 x2 r2)
  | lte cmp x1 x2   = node l1 x1 merged
  | otherwise       = mergeTree cmp r l
 where
    merged = mergeTree cmp r1 r

instance PQueue Heap where
  priority :: Heap a -> (a -> a -> Ordering)
  priority (Heap cmp _) = cmp

  empty :: (a -> a -> Ordering) -> Heap a
  empty p = Heap p Nil

  isEmpty :: Heap a -> Bool
  isEmpty (Heap _ Nil) = True
  isEmpty _            = False

  insert :: a -> Heap a -> Heap a
  insert x (Heap cmp h) = Heap cmp (mergeTree cmp (Node 1 Nil x Nil) h)

  extract :: Heap a -> a
  extract (Heap _ (Node _ _ x _))   = x
  extract (Heap _ Nil)              = error "extract from empty heap"

  discard :: Heap a -> Heap a
  discard (Heap cmp (Node _ l _ r)) = Heap cmp (mergeTree cmp l r)
  discard (Heap cmp Nil)            = error "discard from empty heap"
