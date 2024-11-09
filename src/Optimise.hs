module Optimise where

import Data.Function (on)

import Data.Array
import Data.List (maximumBy)

import Game
import Util

knapsack :: forall name weight value. (Ord weight, Num weight, Ord value, Num value) => [(name, weight, value)] -> weight -> value
knapsack wvs c = maximumElse 0 [ v + knapsack wvs (c - w) | (_,w,v) <- wvs , w <= c ]

knapsack' :: forall name weight value. (Ix weight, Num weight, Ord value, Num value) => [(name, weight, value)] -> weight -> value
knapsack' wvs c = table ! c
  where table :: Array weight value
        table = tabulate (0, c) mknapsack

        mknapsack :: weight -> value
        mknapsack c = maximumElse 0 [ v + table ! (c - w) | (_,w,v) <- wvs , w <= c ]

knapsack'' :: forall name weight value. (Ix weight, Num weight, Ord value, Num value) => [(name, weight, value)] -> weight -> (value, [name])
knapsack'' wvs c = table ! c
  where table :: Array weight (value, [name])
        table = tabulate (0,c) mknapsack

        mknapsack :: weight -> (value, [name])
        mknapsack c = maximumBy (compare `on` fst) ((0, []) : candidates)
          where
            candidates = [ (v + v', n : ns) | (n, w, v) <- wvs, w <= c, let (v', ns) = table ! (c - w)]

bknapsack :: forall name weight value. (Ord name, Ord weight, Num weight, Ord value, Num value) => [(name, weight, value)] -> weight -> (value, [name])
bknapsack wvs c = maximumBy (compare `on` fst) ((0, []) : candidates)
  where
    candidates = [ (v + v', n : ns) | (n, w, v) <- wvs, w <= c, let wvs' = filter (\(n', _, _) -> n' /= n) wvs, let (v', ns) = bknapsack wvs' (c - w) ]

bknapsack' :: forall name weight value. (Ord weight, Num weight, Ord value, Num value) => [(name, weight, value)] -> Int -> weight -> (value, [name])
bknapsack' wvs i c = maximumBy (compare `on` fst) ((0, []) : candidates)
  where
    candidates = [ (v + v', n : ns) | j <- [1..i], let (n, w, v) = wvs !! (j - 1), w <= c, let (v', ns) = bknapsack' wvs (j - 1) (c - w)]

bknapsack'' :: forall name weight value. (Ord name, Ix weight, Ord weight, Num weight, Ord value, Num value) => [(name, weight, value)] -> weight -> (value, [name])
bknapsack'' wvs c = table ! (n, c)
  where
    n = length wvs
    table :: Array (Int, weight) (value, [name])
    table = tabulate ((0, 0), (n, c)) mknapsack

    mknapsack :: (Int, weight) -> (value, [name])
    mknapsack (0, _) = (0, [])
    mknapsack (_, c') | c' < 0 = (0, [])
    mknapsack (i, c') = maximumBy (compare `on` fst) ((0, []) : candidates)
      where
        (n', w, v) = wvs !! (i - 1)
        candidates = (table ! (i - 1, c')) : [ (v + v', n' : ns) | w <= c', let (v', ns) = table ! (i - 1, c' - w) ]

optimise :: GameState -> Source -> (Growth, [PlanetId])
optimise st s@(Source p) = bknapsack'' (targetPlanets st s) (shipsOnPlanet st p)
