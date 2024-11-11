module AdjList where

import Graph
import Data.Maybe (fromMaybe)

newtype AdjList e v = AdjList [(v, [e])] deriving Show

instance (Eq e, Edge e v) => Graph (AdjList e v) e v where
  vertices  (AdjList ves)       =  map fst ves
  edges     (AdjList ves)       = concatMap snd ves
  edgesFrom (AdjList ves) s     =  fromMaybe [] (lookup s ves)
  edgesTo   (AdjList ves) t     = [ e | (_, es) <- ves, e <- es, target e == t ]
  velem v   adj@(AdjList ves)   =  v `elem` vertices adj
  eelem e   adj@(AdjList ves)   =  e `elem` edges adj
