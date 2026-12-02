{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ConstraintKinds #-}
module AoCUtils.Generics.Map (
  Map(..)
) where

import qualified Data.Map.Lazy as ML
import qualified Data.Set as S
import qualified Data.HashMap.Lazy as HML
import qualified Data.HashSet as HS
import qualified Data.IntMap.Lazy as IML
import qualified Data.IntSet as IS
import Data.Kind (Type)
import Data.Hashable (Hashable)

class Map m where
  type Key m :: Type
  type KeySet m :: Type
  empty :: m v
  singleton :: Key m -> v -> m v
  fromList :: [(Key m, v)] -> m v
  insert :: Key m -> v -> m v -> m v


instance Ord k => Map (ML.Map k) where
  type Key (ML.Map k) = k
  type KeySet (ML.Map k) = S.Set k
  empty :: ML.Map k v
  empty = ML.empty
  singleton :: k -> v -> ML.Map k v
  singleton = ML.singleton
  fromList :: [(k, v)] -> ML.Map k v
  fromList = ML.fromList
  insert :: k -> v -> ML.Map k v -> ML.Map k v
  insert = ML.insert

instance Hashable k => Map (HML.HashMap k) where
  type Key (HML.HashMap k) = k
  type KeySet (HML.HashMap k) = HS.HashSet k
  empty :: HML.HashMap k v
  empty = HML.empty
  singleton :: k -> v -> HML.HashMap k v
  singleton = HML.singleton
  fromList :: [(k, v)] -> HML.HashMap k v
  fromList = HML.fromList
  insert :: k -> v -> HML.HashMap k v -> HML.HashMap k v
  insert = HML.insert

instance Map IML.IntMap where
  type Key IML.IntMap = Int
  type KeySet IML.IntMap = IS.IntSet
  empty :: IML.IntMap v
  empty = IML.empty
  singleton :: Int -> v -> IML.IntMap v
  singleton = IML.singleton
  fromList :: [(Int, v)] -> IML.IntMap v
  fromList = IML.fromList
  insert :: Int -> v -> IML.IntMap v -> IML.IntMap v
  insert = IML.insert