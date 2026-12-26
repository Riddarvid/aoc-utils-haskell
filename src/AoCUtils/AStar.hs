{-# LANGUAGE ScopedTypeVariables #-}

-- Currently only implemented using Ord Map/Heap
module AoCUtils.AStar
  ( aStar,
  )
where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.OrdPSQ (OrdPSQ)
import qualified Data.OrdPSQ as PQ
import Data.List.NonEmpty (NonEmpty ((:|)))

type PredMap a = Map a (Maybe a, Int)

type AStarHeap a = OrdPSQ a Int ()

type AStarState a = (PredMap a, AStarHeap a)

type ShortestPath a = NonEmpty (a, Int)

aStar :: (Ord a) => a -> (a -> [(a, Int)]) -> (a -> Bool) -> (a -> Int) -> Maybe (ShortestPath a)
aStar start neighbors isGoal heuristic = aStar' neighbors isGoal heuristic startState
  where
    startState = mkStartState heuristic start

mkStartState :: (a -> Int) -> a -> AStarState a
mkStartState heuristic x = (startMap, startSet)
  where
    startMap = Map.singleton x (Nothing, 0)
    startSet = PQ.singleton x (heuristic x) ()

-- PredMap holds the best known costs.
-- openSet holds the best known estimates.
aStar' :: forall a. (Ord a) => (a -> [(a, Int)]) -> (a -> Bool) -> (a -> Int) -> AStarState a -> Maybe (ShortestPath a)
aStar' neighbors isGoal heuristic = go
  where
    go :: AStarState a -> Maybe (ShortestPath a)
    go (predMap, openSet) = case PQ.minView openSet of
      Nothing -> Nothing
      Just (current, _, (), openSet') -> if isGoal current
        then Just $ pathFromPredMap predMap current
        else case Map.lookup current predMap of
          Nothing -> error "current not in predMap. Should never happen."
          Just (_, currentCost) -> go newState
            where
              newState = foldr (handleNeighbor' current currentCost) (predMap, openSet') $ neighbors current
    handleNeighbor' :: a -> Int -> (a, Int) -> AStarState a -> AStarState a
    handleNeighbor' = handleNeighbor heuristic

handleNeighbor :: Ord a => (a -> Int) -> a -> Int -> (a, Int) -> AStarState a -> AStarState a
handleNeighbor heuristic current currentCost (neighbor, edgeCost) state@(predMap, openSet)
  | isCheaper tentativeCost neighbor predMap = (predMap', openSet')
  | otherwise = state
  where
    tentativeCost = currentCost + edgeCost
    predMap' = Map.insert neighbor (Just current, tentativeCost) predMap
    newEstimate = tentativeCost + heuristic neighbor
    openSet' = PQ.insert neighbor newEstimate () openSet

-- True if cheaper or entry does not exist.
isCheaper :: Ord a => Int -> a -> PredMap a -> Bool
isCheaper cost node predMap = case Map.lookup node predMap of
  Nothing -> True
  Just (_, otherCost) -> cost < otherCost

pathFromPredMap :: forall a. Ord a => PredMap a -> a -> ShortestPath a
pathFromPredMap predMap = go []
  where
    go :: [(a, Int)] -> a -> ShortestPath a
    go path node = case mPred of
      Nothing -> nextElem :| path
      Just predecessor -> go (nextElem : path) predecessor
      where
        nextElem = (node, cost)
        (mPred, cost) = predLookup node predMap

predLookup :: Ord k => k -> Map k a -> a
predLookup node predMap = case Map.lookup node predMap of
  Nothing -> error "Path node not in predMap. Only call this function on a map containing the full path to end."
  Just res -> res