{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

module Language.LSP.Protocol.Utils.SMethodMap (
  SMethodMap,
  singleton,
  insert,
  delete,
  member,
  lookup,
  map,
  foldrWithKey,
) where

import Data.Dependent.Map (DMap)
import qualified Data.Dependent.Map as DMap
import Data.Kind (Type)
import Prelude hiding (lookup, map)

import Language.LSP.Protocol.Message (Method (..), SMethod (..))

-- Previously, this type was a much simpler alternative to a full dependent map. However,
-- it lacked `foldrWithKey`, which will be needed to merge static registrations into 
-- `ServerCapabilities`. For this reason, I have *temporarily* changed this to use a full
-- dependent map. This may not be desirable for the HLS team, so be sure to revisit this later.

-- | A specialized alternative to a full dependent map for use with 'SMethod'.
data SMethodMap (v :: Method f t -> Type)
  = SMethodMap !(DMap SMethod v)

singleton :: SMethod a -> v a -> SMethodMap v
singleton k v = SMethodMap (DMap.singleton k v)

insert :: SMethod a -> v a -> SMethodMap v -> SMethodMap v
insert k v (SMethodMap dmap) = SMethodMap (DMap.insert k v dmap)

delete ::
  forall f t (a :: Method f t) (v :: Method f t -> Type).
  SMethod a ->
  SMethodMap v ->
  SMethodMap v
delete k (SMethodMap dmap) = SMethodMap (DMap.delete k dmap)

member ::
  forall f t (a :: Method f t) (v :: Method f t -> Type).
  SMethod a ->
  SMethodMap v ->
  Bool
member k (SMethodMap dmap) = DMap.member k dmap

lookup :: SMethod a -> SMethodMap v -> Maybe (v a)
lookup k (SMethodMap dmap) = DMap.lookup k dmap

map :: (forall a. u a -> v a) -> SMethodMap u -> SMethodMap v
map f (SMethodMap dmap) = SMethodMap (DMap.map f dmap)

foldrWithKey ::
  (forall a. SMethod a -> u a -> b -> b) ->
  b ->
  SMethodMap u ->
  b
foldrWithKey f a (SMethodMap dmap) = 
  DMap.foldrWithKey f a dmap

instance Semigroup (SMethodMap v) where
  SMethodMap xs <> SMethodMap ys = SMethodMap (xs <> ys)

instance Monoid (SMethodMap v) where
  mempty = SMethodMap mempty
