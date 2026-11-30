{-# OPTIONS -fno-warn-orphans #-}

module Pinafore.Language.Value.EntityMap where

import Import

deriving newtype instance HasVariance EntityMap

deriving newtype instance HasVariance EntityFiniteSet

entitySetFromList :: [MeetType Entity v] -> EntityFiniteSet v
entitySetFromList evs = MkEntityFiniteSet $ entityMapFromList $ fmap (\(MkMeetType ev) -> ev) evs

entitySetInsert :: MeetType Entity v -> EntityFiniteSet v -> EntityFiniteSet v
entitySetInsert (BothMeetType e v) (MkEntityFiniteSet m) = MkEntityFiniteSet $ insertMap e v m

entitySetSingle :: MeetType Entity v -> EntityFiniteSet v
entitySetSingle (BothMeetType e v) = MkEntityFiniteSet $ singletonMap e v

-- This codec preserves entity keys. The strict variant rejects insertions
-- outside the visible subset and ignores deletions outside that subset.
entityFiniteSetCodecChangeLens ::
    forall a b. (a -> Entity) -> Bool -> Codec a b -> ChangeLens (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)
entityFiniteSetCodecChangeLens key strict (MkCodec amb ba) = withEntityFiniteSetKey key $ let
    clRead :: ReadFunction (EntityFiniteSetReader a) (EntityFiniteSetReader b)
    clRead mr KeyReadKeys = do
        allkeys <- mr KeyReadKeys
        ofilterM (\k -> fmap (isJust . (>>= amb)) $ mr $ KeyReadItem k ReadWhole) allkeys
    clRead mr (KeyReadItem k ReadWhole) = fmap (>>= amb) $ mr $ KeyReadItem k ReadWhole
    clUpdate :: forall m. MonadIO m => EntityFiniteSetUpdate a -> Readable m (EntityFiniteSetReader a) -> m [EntityFiniteSetUpdate b]
    clUpdate (KeySetUpdateAdd a) _ = return $ fmap KeySetUpdateAdd $ toList $ amb a
    clUpdate (KeySetUpdateRemove a) _ = return $ fmap KeySetUpdateRemove $ toList $ amb a
    clUpdate KeySetUpdateClear _ = return [KeySetUpdateClear]
    putEdit :: forall m. MonadIO m => EntityFiniteSetEdit b -> Readable m (EntityFiniteSetReader a) -> m (Maybe [EntityFiniteSetEdit a])
    putEdit (KeyEditItem _ e) _ = never e
    putEdit (KeyEditInsertReplace b) _ =
        return
            $ if strict && isNothing (amb $ ba b) then Nothing else Just [KeyEditInsertReplace $ ba b]
    putEdit (KeyEditDelete k) mr = do
        visible <- fmap isJust $ clRead mr $ KeyReadItem k ReadWhole
        return $ Just $ if strict && not visible then [] else [KeyEditDelete k]
    putEdit KeyEditClear mr = do
        allkeys <- clRead mr KeyReadKeys
        return $ Just $ fmap KeyEditDelete $ toList allkeys
    clPutEdits :: forall m. MonadIO m => [EntityFiniteSetEdit b] -> Readable m (EntityFiniteSetReader a) -> m (Maybe [EntityFiniteSetEdit a])
    clPutEdits = clPutEditsFromPutEdit putEdit
    in MkChangeLens{..}

-- Rekeying is needed when exposing a model through a different public identity.
entityFiniteSetBijectionChangeLens ::
    forall a b. (a -> Entity) -> (b -> Entity) -> Bijection a b -> ChangeLens (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)
entityFiniteSetBijectionChangeLens ka kb (MkIsomorphism ab ba) = withEntityFiniteSetKey ka $ withEntityFiniteSetKey kb $ let
    clRead :: ReadFunction (EntityFiniteSetReader a) (EntityFiniteSetReader b)
    clRead mr = mSubjectToReadable $ fmap (entityFiniteSetFromList kb . fmap ab) $ entityFiniteSetReadItems mr
    clUpdate :: forall m. MonadIO m => EntityFiniteSetUpdate a -> Readable m (EntityFiniteSetReader a) -> m [EntityFiniteSetUpdate b]
    clUpdate (KeySetUpdateAdd a) _ = return [KeySetUpdateAdd $ ab a]
    clUpdate (KeySetUpdateRemove a) _ = return [KeySetUpdateRemove $ ab a]
    clUpdate KeySetUpdateClear _ = return [KeySetUpdateClear]
    putEdit :: forall m. MonadIO m => EntityFiniteSetEdit b -> Readable m (EntityFiniteSetReader a) -> m (Maybe [EntityFiniteSetEdit a])
    putEdit (KeyEditItem _ e) _ = never e
    putEdit (KeyEditInsertReplace b) _ = return $ Just [KeyEditInsertReplace $ ba b]
    putEdit (KeyEditDelete k) mr = do
        item <- clRead mr $ KeyReadItem k ReadWhole
        return $ Just $ fmap (KeyEditDelete . ka . ba) $ toList item
    putEdit KeyEditClear _ = return $ Just [KeyEditClear]
    clPutEdits :: forall m. MonadIO m => [EntityFiniteSetEdit b] -> Readable m (EntityFiniteSetReader a) -> m (Maybe [EntityFiniteSetEdit a])
    clPutEdits = clPutEditsFromPutEdit putEdit
    in MkChangeLens{..}

-- Compatibility with storage APIs that still expose item-keyed finite sets.
entityFiniteSetToFiniteSetChangeLens :: forall a. (a -> Entity) -> ChangeLens (EntityFiniteSetUpdate a) (FiniteSetUpdate a)
entityFiniteSetToFiniteSetChangeLens key = giveConstraint (contramap key eqEquivalence) $ let
    clRead :: ReadFunction (EntityFiniteSetReader a) (FiniteSetReader a)
    clRead mr MapReadKeys = fmap setFromList $ entityFiniteSetReadItems mr
    clRead mr (MapReadKey a) = mr $ KeyReadItem (key a) ReadWhole
    clRead _ (MapReadValue _ rt) = never rt
    clUpdate :: forall m. MonadIO m => EntityFiniteSetUpdate a -> Readable m (EntityFiniteSetReader a) -> m [FiniteSetUpdate a]
    clUpdate (KeySetUpdateAdd a) _ = return [MapUpdateSet a ()]
    clUpdate (KeySetUpdateRemove a) _ = return [MapUpdateDelete a]
    clUpdate KeySetUpdateClear _ = return [MapUpdateClear]
    clPutEdits :: forall m. MonadIO m => [FiniteSetEdit a] -> Readable m (EntityFiniteSetReader a) -> m (Maybe [EntityFiniteSetEdit a])
    clPutEdits = clPutEditsFromSimplePutEdit $ \case
        MapEditValue _ e -> never e
        MapEditSet a () -> return $ Just [KeyEditInsertReplace a]
        MapEditDelete a -> return $ Just [KeyEditDelete $ key a]
        MapEditClear -> return $ Just [KeyEditClear]
    in MkChangeLens{..}

entityFiniteSetKeyChangeLens :: forall a. (a -> Entity) -> ChangeLens (EntityFiniteSetUpdate a) (KeyUpdate (EntityFiniteSet a) (ConstWholeUpdate a))
entityFiniteSetKeyChangeLens key = let
    clRead :: ReadFunction (EntityFiniteSetReader a) (EntityFiniteSetReader a)
    clRead mr = mr
    clUpdate :: forall m. MonadIO m => EntityFiniteSetUpdate a -> Readable m (EntityFiniteSetReader a) -> m [KeyUpdate (EntityFiniteSet a) (ConstWholeUpdate a)]
    clUpdate (KeySetUpdateAdd a) _ = return [KeyUpdateInsertReplace a]
    clUpdate (KeySetUpdateRemove a) _ = return [KeyUpdateDelete $ key a]
    clUpdate KeySetUpdateClear _ = return [KeyUpdateClear]
    clPutEdits :: forall m. MonadIO m => [EntityFiniteSetEdit a] -> Readable m (EntityFiniteSetReader a) -> m (Maybe [EntityFiniteSetEdit a])
    clPutEdits edits _ = return $ Just edits
    in MkChangeLens{..}

entityFiniteSetSumKey :: (a -> Entity) -> (b -> Entity) -> Either a b -> Entity
entityFiniteSetSumKey ka _ (Left a) = hashToEntity $ \s -> [s ("FiniteSetModel.Left" :: Text), s $ ka a]
entityFiniteSetSumKey _ kb (Right b) = hashToEntity $ \s -> [s ("FiniteSetModel.Right" :: Text), s $ kb b]

entityFiniteSetProductKey :: (a -> Entity) -> (b -> Entity) -> (a, b) -> Entity
entityFiniteSetProductKey ka kb (a, b) = hashToEntity $ \s -> [s ("FiniteSetModel.Pair" :: Text), s $ ka a, s $ kb b]

entityFiniteSetSumChangeLens ::
    forall a b. (a -> Entity) -> (b -> Entity) -> ChangeLens (PairUpdate (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) (EntityFiniteSetUpdate (Either a b))
entityFiniteSetSumChangeLens ka kb = withEntityFiniteSetKey ka $ withEntityFiniteSetKey kb $ withEntityFiniteSetKey (entityFiniteSetSumKey ka kb) $ let
    clRead :: ReadFunction (PairUpdateReader (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) (EntityFiniteSetReader (Either a b))
    clRead mr = mSubjectToReadable $ do
        aa <- entityFiniteSetReadItems $ firstReadFunction mr
        bb <- entityFiniteSetReadItems $ secondReadFunction mr
        return $ entityFiniteSetFromList (entityFiniteSetSumKey ka kb) $ fmap Left aa ++ fmap Right bb
    clUpdate :: forall m. MonadIO m => PairUpdate (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) -> m [EntityFiniteSetUpdate (Either a b)]
    clUpdate (MkTupleUpdate SelectFirst (KeySetUpdateAdd a)) _ = return [KeySetUpdateAdd $ Left a]
    clUpdate (MkTupleUpdate SelectFirst (KeySetUpdateRemove a)) _ = return [KeySetUpdateRemove $ Left a]
    clUpdate (MkTupleUpdate SelectSecond (KeySetUpdateAdd b)) _ = return [KeySetUpdateAdd $ Right b]
    clUpdate (MkTupleUpdate SelectSecond (KeySetUpdateRemove b)) _ = return [KeySetUpdateRemove $ Right b]
    clUpdate _ mr = getReplaceUpdates $ clRead mr
    putEdit :: forall m. MonadIO m => EntityFiniteSetEdit (Either a b) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) -> m (Maybe [PairUpdateEdit (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)])
    putEdit (KeyEditItem _ e) _ = never e
    putEdit (KeyEditInsertReplace (Left a)) _ = return $ Just [MkTupleUpdateEdit SelectFirst $ KeyEditInsertReplace a]
    putEdit (KeyEditInsertReplace (Right b)) _ = return $ Just [MkTupleUpdateEdit SelectSecond $ KeyEditInsertReplace b]
    putEdit (KeyEditDelete k) mr = do
        item <- clRead mr $ KeyReadItem k ReadWhole
        return $ Just $ case item of
            Nothing -> []
            Just (Left a) -> [MkTupleUpdateEdit SelectFirst $ KeyEditDelete $ ka a]
            Just (Right b) -> [MkTupleUpdateEdit SelectSecond $ KeyEditDelete $ kb b]
    putEdit KeyEditClear _ = return $ Just [MkTupleUpdateEdit SelectFirst KeyEditClear, MkTupleUpdateEdit SelectSecond KeyEditClear]
    clPutEdits :: forall m. MonadIO m => [EntityFiniteSetEdit (Either a b)] -> Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) -> m (Maybe [PairUpdateEdit (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)])
    clPutEdits = clPutEditsFromPutEdit putEdit
    in MkChangeLens{..}

-- A derived read-only view can always replace its contents from the new reader.
entityFiniteSetReadOnlyChangeLens ::
    forall update a.
    (a -> Entity) ->
    (forall m. MonadIO m => Readable m (UpdateReader update) -> m (EntityFiniteSet a)) ->
    ChangeLens update (ReadOnlyUpdate (EntityFiniteSetUpdate a))
entityFiniteSetReadOnlyChangeLens key readSet = withEntityFiniteSetKey key $ let
    clRead :: ReadFunction (UpdateReader update) (EntityFiniteSetReader a)
    clRead mr = mSubjectToReadable $ readSet mr
    clUpdate :: forall m. MonadIO m => update -> Readable m (UpdateReader update) -> m [ReadOnlyUpdate (EntityFiniteSetUpdate a)]
    clUpdate _ mr = fmap (fmap MkReadOnlyUpdate) $ getReplaceUpdates $ clRead mr
    in MkChangeLens{clPutEdits = clPutEditsNone, ..}

-- Intersection and union both prefer the left payload for a shared entity.
entityFiniteSetCombineChangeLens ::
    forall a.
    Bool ->
    ChangeLens (PairUpdate (EntityFiniteSetUpdate (MeetType Entity a)) (EntityFiniteSetUpdate (MeetType Entity a))) (ReadOnlyUpdate (EntityFiniteSetUpdate (MeetType Entity a)))
entityFiniteSetCombineChangeLens intersecting = withEntityFiniteSetKey (meet1 :: MeetType Entity a -> Entity) $ let
    clRead :: ReadFunction (PairUpdateReader (EntityFiniteSetUpdate (MeetType Entity a)) (EntityFiniteSetUpdate (MeetType Entity a))) (EntityFiniteSetReader (MeetType Entity a))
    clRead mr KeyReadKeys = do
        aa <- firstReadFunction mr KeyReadKeys
        bb <- secondReadFunction mr KeyReadKeys
        return $ if intersecting then intersection aa bb else union aa bb
    clRead mr (KeyReadItem k ReadWhole) = do
        a <- firstReadFunction mr $ KeyReadItem k ReadWhole
        b <- secondReadFunction mr $ KeyReadItem k ReadWhole
        return $ if intersecting then a <* b else a <|> b
    updates :: forall m. MonadIO m => PairUpdate (EntityFiniteSetUpdate (MeetType Entity a)) (EntityFiniteSetUpdate (MeetType Entity a)) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate (MeetType Entity a)) (EntityFiniteSetUpdate (MeetType Entity a))) -> m [EntityFiniteSetUpdate (MeetType Entity a)]
    updates (MkTupleUpdate SelectFirst (KeySetUpdateAdd a)) mr = do
        b <- secondReadFunction mr $ KeyReadItem (meet1 a) ReadWhole
        return
            $ if intersecting
                then if isJust b then [KeySetUpdateAdd a] else []
                else fmap KeySetUpdateRemove (toList b) ++ [KeySetUpdateAdd a]
    updates (MkTupleUpdate SelectFirst (KeySetUpdateRemove a)) mr = do
        b <- secondReadFunction mr $ KeyReadItem (meet1 a) ReadWhole
        return $ [KeySetUpdateRemove a] ++ if intersecting then [] else fmap KeySetUpdateAdd (toList b)
    updates (MkTupleUpdate SelectSecond (KeySetUpdateAdd b)) mr = do
        a <- firstReadFunction mr $ KeyReadItem (meet1 b) ReadWhole
        return $ if intersecting then fmap KeySetUpdateAdd (toList a) else if isJust a then [] else [KeySetUpdateAdd b]
    updates (MkTupleUpdate SelectSecond (KeySetUpdateRemove b)) mr = do
        a <- firstReadFunction mr $ KeyReadItem (meet1 b) ReadWhole
        return $ if intersecting then fmap KeySetUpdateRemove (toList a) else if isJust a then [] else [KeySetUpdateRemove b]
    updates _ mr = getReplaceUpdates $ clRead mr
    clUpdate :: forall m. MonadIO m => PairUpdate (EntityFiniteSetUpdate (MeetType Entity a)) (EntityFiniteSetUpdate (MeetType Entity a)) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate (MeetType Entity a)) (EntityFiniteSetUpdate (MeetType Entity a))) -> m [ReadOnlyUpdate (EntityFiniteSetUpdate (MeetType Entity a))]
    clUpdate u mr = fmap (fmap MkReadOnlyUpdate) $ updates u mr
    in MkChangeLens{clPutEdits = clPutEditsNone, ..}

entityFiniteSetProductChangeLens ::
    forall a b.
    (a -> Entity) ->
    (b -> Entity) ->
    ChangeLens (PairUpdate (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) (ReadOnlyUpdate (EntityFiniteSetUpdate (a, b)))
entityFiniteSetProductChangeLens ka kb = withEntityFiniteSetKey (entityFiniteSetProductKey ka kb) $ let
    clRead :: ReadFunction (PairUpdateReader (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) (EntityFiniteSetReader (a, b))
    clRead mr = mSubjectToReadable $ do
        aa <- entityFiniteSetReadItems $ firstReadFunction mr
        bb <- entityFiniteSetReadItems $ secondReadFunction mr
        return $ entityFiniteSetFromList (entityFiniteSetProductKey ka kb) [(a, b) | a <- aa, b <- bb]
    updates :: forall m. MonadIO m => PairUpdate (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) -> m [EntityFiniteSetUpdate (a, b)]
    updates (MkTupleUpdate SelectFirst (KeySetUpdateAdd a)) mr = fmap (fmap $ KeySetUpdateAdd . (a,)) $ entityFiniteSetReadItems $ secondReadFunction mr
    updates (MkTupleUpdate SelectFirst (KeySetUpdateRemove a)) mr = fmap (fmap $ KeySetUpdateRemove . (a,)) $ entityFiniteSetReadItems $ secondReadFunction mr
    updates (MkTupleUpdate SelectSecond (KeySetUpdateAdd b)) mr = fmap (fmap $ KeySetUpdateAdd . (,b)) $ entityFiniteSetReadItems $ firstReadFunction mr
    updates (MkTupleUpdate SelectSecond (KeySetUpdateRemove b)) mr = fmap (fmap $ KeySetUpdateRemove . (,b)) $ entityFiniteSetReadItems $ firstReadFunction mr
    updates _ mr = getReplaceUpdates $ clRead mr
    clUpdate :: forall m. MonadIO m => PairUpdate (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (EntityFiniteSetUpdate b)) -> m [ReadOnlyUpdate (EntityFiniteSetUpdate (a, b))]
    clUpdate u mr = fmap (fmap MkReadOnlyUpdate) $ updates u mr
    in MkChangeLens{clPutEdits = clPutEditsNone, ..}

entityFiniteSetIntersectSetChangeLens ::
    forall a.
    (a -> Entity) ->
    ChangeLens (PairUpdate (EntityFiniteSetUpdate a) (PartialSetUpdate a)) (ReadOnlyUpdate (EntityFiniteSetUpdate a))
entityFiniteSetIntersectSetChangeLens key = withEntityFiniteSetKey key $ let
    visible :: forall m. MonadIO m => Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (PartialSetUpdate a)) -> a -> m Bool
    visible mr a = secondReadFunction mr $ MkTupleUpdateReader (MkFunctionSelector a) ReadWhole
    clRead :: ReadFunction (PairUpdateReader (EntityFiniteSetUpdate a) (PartialSetUpdate a)) (EntityFiniteSetReader a)
    clRead mr = mSubjectToReadable $ do
        aa <- entityFiniteSetReadItems $ firstReadFunction mr
        filtered <- filterM (visible mr) aa
        return $ entityFiniteSetFromList key filtered
    updates :: forall m. MonadIO m => PairUpdate (EntityFiniteSetUpdate a) (PartialSetUpdate a) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (PartialSetUpdate a)) -> m [EntityFiniteSetUpdate a]
    updates (MkTupleUpdate SelectFirst KeySetUpdateClear) _ = return [KeySetUpdateClear]
    updates (MkTupleUpdate SelectFirst u@(KeySetUpdateAdd a)) mr = do
        keep <- visible mr a
        return $ if keep then [u] else []
    updates (MkTupleUpdate SelectFirst u@(KeySetUpdateRemove a)) mr = do
        keep <- visible mr a
        return $ if keep then [u] else []
    updates (MkTupleUpdate SelectSecond (KnownPartialUpdate (MkTupleUpdate (MkFunctionSelector a) (MkWholeReaderUpdate keep)))) mr = do
        item <- firstReadFunction mr $ KeyReadItem (key a) ReadWhole
        return $ fmap (if keep then KeySetUpdateAdd else KeySetUpdateRemove) $ toList item
    updates (MkTupleUpdate SelectSecond (UnknownPartialUpdate _)) mr = getReplaceUpdates $ clRead mr
    clUpdate :: forall m. MonadIO m => PairUpdate (EntityFiniteSetUpdate a) (PartialSetUpdate a) -> Readable m (PairUpdateReader (EntityFiniteSetUpdate a) (PartialSetUpdate a)) -> m [ReadOnlyUpdate (EntityFiniteSetUpdate a)]
    clUpdate u mr = fmap (fmap MkReadOnlyUpdate) $ updates u mr
    in MkChangeLens{clPutEdits = clPutEditsNone, ..}
