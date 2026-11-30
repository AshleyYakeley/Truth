module Pinafore.Base.EntityMap where

import Changes.Core
import Shapes

import Pinafore.Base.Entity

newtype EntityMap (v :: Type) = MkEntityMap
    { unEntityMap :: HashMap Entity v
    }
    deriving newtype (Functor, Foldable, Semigroup, Monoid, MonoFoldable, GrowingAppend, IsMap)

instance Traversable EntityMap where
    traverse afb (MkEntityMap m) = fmap MkEntityMap $ traverse afb m

instance MonoFunctor (EntityMap v)

instance MonoTraversable (EntityMap v)

type instance Element (EntityMap v) = v

instance RepresentationalRole EntityMap where
    representationalCoercion MkCoercion = MkCoercion

instance MaybeRepresentational EntityMap where
    maybeRepresentational = Just Dict

instance ItemContainer (EntityMap v) where
    type Item (EntityMap v) = (Entity, v)

instance SetContainer (EntityMap v) where
    type ContainerKey (EntityMap v) = Entity
    member k (MkEntityMap m) = member k m
    notMember key set = not $ member key set
    union (MkEntityMap a) (MkEntityMap b) = MkEntityMap $ union a b
    difference (MkEntityMap a) (MkEntityMap b) = MkEntityMap $ difference a b
    intersection (MkEntityMap a) (MkEntityMap b) = MkEntityMap $ intersection a b
    keys m = fmap fst $ entityMapToList m

instance KeyContainer (EntityMap v)

entityMapToList :: EntityMap v -> [(Entity, v)]
entityMapToList = mapToList

entityMapFromList :: [(Entity, v)] -> EntityMap v
entityMapFromList = mapFromList

entityMapListIso :: Bijection [(Entity, t)] (EntityMap t)
entityMapListIso = MkIsomorphism mapFromList mapToList

entityMapLookup :: Entity -> EntityMap v -> Maybe v
entityMapLookup = lookup

entityMapInsert :: Entity -> v -> EntityMap v -> EntityMap v
entityMapInsert = insertMap

entityMapDelete :: Entity -> EntityMap v -> EntityMap v
entityMapDelete = deleteMap

entityMapSingle :: Entity -> v -> EntityMap v
entityMapSingle = singletonMap

entityMapKeys :: EntityMap v -> [Entity]
entityMapKeys = keys

entityMapValues :: EntityMap v -> [v]
entityMapValues m = fmap snd $ mapToList m

entityMapMember :: Entity -> EntityMap v -> Bool
entityMapMember = member

entityMapContains :: EntityMap v -> Entity -> Bool
entityMapContains em k = entityMapMember k em

newtype EntityFiniteSet v = MkEntityFiniteSet {unEntityFiniteSet :: EntityMap v} deriving newtype (Functor, Semigroup, Monoid, MonoFoldable, GrowingAppend)

instance RepresentationalRole EntityFiniteSet where
    representationalCoercion MkCoercion = MkCoercion

instance MaybeRepresentational EntityFiniteSet where
    maybeRepresentational = Just Dict

type instance Element (EntityFiniteSet v) = v

instance ItemContainer (EntityFiniteSet v) where
    type Item (EntityFiniteSet v) = v

instance SetContainer (EntityFiniteSet v) where
    type ContainerKey (EntityFiniteSet v) = Entity
    member k (MkEntityFiniteSet m) = member k m
    notMember key set = not $ member key set
    union (MkEntityFiniteSet a) (MkEntityFiniteSet b) = MkEntityFiniteSet $ union a b
    difference (MkEntityFiniteSet a) (MkEntityFiniteSet b) = MkEntityFiniteSet $ difference a b
    intersection (MkEntityFiniteSet a) (MkEntityFiniteSet b) = MkEntityFiniteSet $ intersection a b
    keys (MkEntityFiniteSet m) = keys m

newtype ItemKeyFunc cont = MkItemKeyFunc {unItemKeyFunc :: Item cont -> ContainerKey cont}

instance Given (ItemKeyFunc (EntityFiniteSet v)) => KeyContainer (EntityFiniteSet v) where
    itemKey = unItemKeyFunc @(EntityFiniteSet v) given
    lookupItem k (MkEntityFiniteSet m) = lookup k m
    insertItem :: Item (EntityFiniteSet v) -> EntityFiniteSet v -> EntityFiniteSet v
    insertItem i (MkEntityFiniteSet m) = MkEntityFiniteSet $ insertMap (itemKey @(EntityFiniteSet v) i) i m
    deleteKey k (MkEntityFiniteSet m) = MkEntityFiniteSet $ deleteMap k m

entitySetToList :: EntityFiniteSet v -> [v]
entitySetToList (MkEntityFiniteSet m) = entityMapValues m

entitySetDelete :: Entity -> EntityFiniteSet v -> EntityFiniteSet v
entitySetDelete e (MkEntityFiniteSet m) = MkEntityFiniteSet $ deleteMap e m

entitySetMember :: Entity -> EntityFiniteSet Entity -> Bool
entitySetMember = member

entitySetContains :: EntityFiniteSet Entity -> Entity -> Bool
entitySetContains es k = entitySetMember k es

-- The key function identifies equivalence classes; values with the same key may
-- carry different payloads.
type EntityFiniteSetUpdate a = KeySetUpdate (EntityFiniteSet a)

type EntityFiniteSetReader a = KeyReader (EntityFiniteSet a) (WholeReader a)

type EntityFiniteSetEdit a = UpdateEdit (EntityFiniteSetUpdate a)

withEntityFiniteSetKey :: forall a r. (a -> Entity) -> (Given (ItemKeyFunc (EntityFiniteSet a)) => r) -> r
withEntityFiniteSetKey key call = give (MkItemKeyFunc key :: ItemKeyFunc (EntityFiniteSet a)) call

entityFiniteSetFromList :: (a -> Entity) -> [a] -> EntityFiniteSet a
entityFiniteSetFromList key = MkEntityFiniteSet . entityMapFromList . fmap (\a -> (key a, a))

entityFiniteSetReadItems :: MonadIO m => Readable m (EntityFiniteSetReader a) -> m [a]
entityFiniteSetReadItems mr = do
    allkeys <- mr KeyReadKeys
    fmap catMaybes $ for (toList allkeys) $ \key -> mr $ KeyReadItem key ReadWhole
