{-# LANGUAGE TypeFamilies #-}

module Lib.Graph (
    Graph,
    fromEdges,
    undirected,
    neighbors,
    roots,
    bfsLevels,
    distanceTo,
    distance
) where

import           Data.Bifunctor  (Bifunctor (second))
import           Data.List       (findIndex, foldl')
import qualified Data.Map.Strict as Map
import           Data.Maybe      (fromMaybe)
import qualified Data.Set        as Set

newtype Graph k = Graph {
    adj :: Map.Map k (Set.Set k)
} deriving Show

fromEdges :: Ord k => [(k, k)] -> Graph k
fromEdges = Graph
  . Map.fromListWith Set.union
  . map (second Set.singleton)

undirected :: Ord k => Graph k -> Graph k
undirected (Graph m)
    = fromEdges [
        edge
        | (src, dsts) <- Map.toList m
        , dst         <- Set.toList dsts
        , edge      <- [(src, dst), (dst, src)]
    ]

neighbors :: Ord k => Graph k -> k -> [k]
neighbors (Graph g) src
  = Set.toList $ fromMaybe Set.empty (src `Map.lookup` g)

roots :: Ord k => Graph k -> [k]
roots (Graph g)
  = Set.toList $ Map.keysSet g `Set.difference` Set.unions (Map.elems g)

bfsLevels:: forall a. Ord a => (a -> [a]) -> a -> [[a]]
bfsLevels next src = go (Set.singleton src) [src]
  where
    go :: Set.Set a -> [a] -> [[a]]
    go _ []          = []
    go seen frontier = let (seen', frontier')
                              = foldl' visit (seen, []) (concatMap next frontier)
                        in frontier : go seen' frontier'

    visit :: (Set.Set a, [a]) -> a -> (Set.Set a, [a])
    visit (seen, found) n
      | n `Set.member` seen = (seen, found)
      | otherwise           = (Set.insert n seen, n : found)

distanceTo
  :: (Ord a)
  => (a -> [a])
  -> (a -> Bool)
  -> a
  -> Maybe Int
distanceTo next isDest = findIndex (any isDest) . bfsLevels next

distance :: Ord k => k -> k -> Graph k -> Maybe Int
distance src dst g = distanceTo (neighbors g) (==dst) src
