{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ConstraintKinds #-}
module AoCUtils.Generics.Set (
  Set(..)
) where

import qualified Data.Set as S
import qualified Data.IntSet as IS
import qualified Data.HashSet as HS
import Data.Kind (Type)
import Data.Hashable (Hashable)

class Set s where
  type Key s :: Type
  empty :: s
  singleton :: Key s -> s
  fromList :: [Key s] -> s
  insert :: Key s -> s -> s
  member :: Key s -> s -> Bool

instance Ord k => Set (S.Set k) where
  type Key (S.Set k) = k
  empty :: S.Set k
  empty = S.empty
  singleton :: k -> S.Set k
  singleton = S.singleton
  fromList :: [k] -> S.Set k
  fromList = S.fromList
  insert :: k -> S.Set k -> S.Set k
  insert = S.insert
  member :: k -> S.Set k -> Bool
  member = S.member

instance Hashable k => Set (HS.HashSet k) where
  type Key (HS.HashSet k) = k
  empty :: HS.HashSet k
  empty = HS.empty
  singleton :: k -> HS.HashSet k
  singleton = HS.singleton
  fromList :: [k] -> HS.HashSet k
  fromList = HS.fromList
  insert :: k -> HS.HashSet k -> HS.HashSet k
  insert = HS.insert
  member :: k -> HS.HashSet k -> Bool
  member = HS.member

instance Set IS.IntSet where
  type Key IS.IntSet = Int
  empty :: IS.IntSet
  empty = IS.empty
  singleton :: Int -> IS.IntSet
  singleton = IS.singleton
  fromList :: [Int] -> IS.IntSet
  fromList = IS.fromList
  insert :: Int -> IS.IntSet -> IS.IntSet
  insert = IS.insert
  member :: Int -> IS.IntSet -> Bool
  member = IS.member