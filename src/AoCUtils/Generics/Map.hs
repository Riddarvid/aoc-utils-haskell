{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ConstraintKinds #-}
module AoCUtils.Generics.Map (
  Map(..),
  IsMap
) where

import qualified Data.Map.Lazy as ML
import qualified Data.HashMap.Lazy as HML
import qualified Data.IntMap.Lazy as IML
import Data.Kind (Type)
import Data.Hashable (Hashable)

type IsMap m k = (Map m, Key m ~ k)

class Map m where
  type Key m :: Type
  empty :: m v
  singleton :: Key m -> v -> m v
  fromList :: [(Key m, v)] -> m v
  insert :: Key m -> v -> m v -> m v


instance Ord k => Map (ML.Map k) where
  type Key (ML.Map k) = k
  empty :: ML.Map k v
  empty = ML.empty
  singleton :: Key (ML.Map k) -> v -> ML.Map k v
  singleton = ML.singleton
  fromList :: [(Key (ML.Map k), v)] -> ML.Map k v
  fromList = ML.fromList
  insert :: Key (ML.Map k) -> v -> ML.Map k v -> ML.Map k v
  insert = ML.insert

instance Hashable k => Map (HML.HashMap k) where
  type Key (HML.HashMap k) = k
  empty :: HML.HashMap k v
  empty = HML.empty
  singleton :: Key (HML.HashMap k) -> v -> HML.HashMap k v
  singleton = HML.singleton
  fromList :: [(Key (HML.HashMap k), v)] -> HML.HashMap k v
  fromList = HML.fromList

instance Map IML.IntMap where
  type Key IML.IntMap = Int
  empty :: IML.IntMap v
  empty = IML.empty
  singleton :: Key IML.IntMap -> v -> IML.IntMap v
  singleton = IML.singleton
  fromList :: [(Key IML.IntMap, v)] -> IML.IntMap v
  fromList = IML.fromList