{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE FlexibleContexts #-}
module AoCUtils.Generics.Constraints (
  IsMap,
  IsSet
) where
import AoCUtils.Generics.Map (Map)
import qualified AoCUtils.Generics.Map as Map
import qualified AoCUtils.Generics.Set as Set
import AoCUtils.Generics.Set (Set)

type IsMap m k = (Map m, Map.Key m ~ k, IsSet (Map.KeySet m) k)

type IsSet s k = (Set s, Set.Key s ~ k)
