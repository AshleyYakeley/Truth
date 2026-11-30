module Pinafore.Language.Value.FiniteSetModel where

import Import
import Pinafore.Language.Type.Ground
import Pinafore.Language.Value.EntityMap
import Pinafore.Language.Value.Model
import Pinafore.Language.Value.SetModel
import Pinafore.Language.Value.WholeModel

data LangFiniteSetModel pq where
    MkLangFiniteSetModel :: (t -> Entity) -> QRange t pq -> WModel (EntityFiniteSetUpdate t) -> LangFiniteSetModel pq

instance CatFunctor (CatRange (->)) (->) LangFiniteSetModel where
    cfmap f (MkLangFiniteSetModel te r v) = MkLangFiniteSetModel te (cfmap f r) v

instance MaybeRepresentational LangFiniteSetModel where
    maybeRepresentational = Nothing

instance HasCCRVariance 'RangeCCRVariance LangFiniteSetModel

instance IsModel (LangFiniteSetModel pq) where
    modelLens f (MkLangFiniteSetModel te tr model) =
        fmap (MkLangFiniteSetModel te tr) $ modelLens f model

instance IsInvertibleModel (LangFiniteSetModel pq) where
    invertibleModelLens f (MkLangFiniteSetModel te tr model) =
        fmap (MkLangFiniteSetModel te tr) $ withEntityFiniteSetKey te $ wInvertibleModelLens f model

newMemFiniteSetModel :: forall a. Action (LangFiniteSetModel '(MeetType Entity a, a))
newMemFiniteSetModel = withEntityFiniteSetKey (meet1 :: MeetType Entity a -> Entity) $ do
    r <- liftIO $ makeMemoryReference mempty $ \_ -> True
    model <- actionLiftLifecycle $ makeReflectingModel $ convertReference r
    return $ meetValueLangFiniteSetModel $ MkWModel model

langFiniteSetModelValue :: (q -> Entity) -> LangFiniteSetModel '(q, q) -> WModel (EntityFiniteSetUpdate q)
langFiniteSetModelValue key (MkLangFiniteSetModel te tr lv) =
    eaMap (entityFiniteSetBijectionChangeLens te key (isoMapCat shimToFunction $ rangeBijection tr)) lv

valueLangFiniteSetModel :: (q -> Entity) -> WModel (EntityFiniteSetUpdate q) -> LangFiniteSetModel '(q, q)
valueLangFiniteSetModel te lv = MkLangFiniteSetModel te identityRange lv

langFiniteSetLookup :: forall a. Entity -> LangFiniteSetModel '(BottomType, a) -> Action a
langFiniteSetLookup e (MkLangFiniteSetModel _ tr wmodel) = do
    mt <- actionModelRead wmodel $ do
        readM $ KeyReadItem e ReadWhole
    t <- actionKnow $ maybeToKnow mt
    return $ shimToFunction (rangeCo tr) t

langFiniteSetFilter :: forall ap aq. (aq -> Bool) -> LangFiniteSetModel '(ap, aq) -> LangFiniteSetModel '(ap, aq)
langFiniteSetFilter f (MkLangFiniteSetModel te tr lv) =
    MkLangFiniteSetModel te tr $ eaMap (entityFiniteSetCodecChangeLens te True $ ifCodec $ f . shimToFunction (rangeCo tr)) lv

langFiniteSetMaybeMap ::
    forall ap aq b. (aq -> Maybe b) -> LangFiniteSetModel '(ap, aq) -> LangFiniteSetModel '(MeetType ap b, b)
langFiniteSetMaybeMap f (MkLangFiniteSetModel te (tr :: _ t _) lv) = let
    tr' :: QRange (MeetType t b) '(MeetType ap b, b)
    tr' = MkRange (iMeetPair (rangeContra tr) id) meet2
    amb :: t -> Maybe (MeetType t b)
    amb t = do
        b <- f $ shimToFunction (rangeCo tr) t
        return $ BothMeetType t b
    in MkLangFiniteSetModel (te . meet1) tr' $ eaMap (entityFiniteSetCodecChangeLens te True $ MkCodec amb meet1) lv

langFiniteSetCollect ::
    forall ap aq b.
    ImmutableWholeModel (aq -> Maybe b) ->
    LangFiniteSetModel '(ap, aq) ->
    LangFiniteSetModel '(MeetType ap b, b)
langFiniteSetCollect (MkImmutableWholeModel mf) (MkLangFiniteSetModel te (tr :: _ t _) lv) = let
    tr' :: QRange (MeetType t b) '(MeetType ap b, b)
    tr' = MkRange (iMeetPair (rangeContra tr) id) meet2
    amb :: Know (aq -> Maybe b) -> (t -> Maybe (MeetType t b))
    amb Unknown _ = Nothing
    amb (Known f) t = do
        b <- f $ shimToFunction (rangeCo tr) t
        return $ BothMeetType t b
    mf' = eaMapReadOnlyWhole amb mf
    in MkLangFiniteSetModel (te . meet1) tr' $ eaMap (bindChangeLens $ \ambf -> entityFiniteSetCodecChangeLens te True $ MkCodec ambf meet1) $ eaPair mf' lv

langFiniteSetModelMeetValue ::
    LangFiniteSetModel '(t, MeetType Entity t) -> WModel (EntityFiniteSetUpdate (MeetType Entity t))
langFiniteSetModelMeetValue (MkLangFiniteSetModel te tr lv) =
    langFiniteSetModelValue meet1 $ MkLangFiniteSetModel te (contraMapRange meet2 tr) lv

meetValueLangFiniteSetModel ::
    WModel (EntityFiniteSetUpdate (MeetType Entity t)) -> LangFiniteSetModel '(MeetType Entity t, t)
meetValueLangFiniteSetModel lv = MkLangFiniteSetModel meet1 (coMapRange meet2 identityRange) lv

langFiniteSetModelMeet ::
    forall t.
    LangFiniteSetModel '(t, MeetType Entity t) ->
    LangFiniteSetModel '(t, MeetType Entity t) ->
    LangFiniteSetModel '(MeetType Entity t, t)
langFiniteSetModelMeet seta setb =
    meetValueLangFiniteSetModel
        $ eaMap (fromReadOnlyRejectingChangeLens . entityFiniteSetCombineChangeLens True)
        $ eaPair (langFiniteSetModelMeetValue seta) (langFiniteSetModelMeetValue setb)

langFiniteSetModelJoin ::
    forall t.
    LangFiniteSetModel '(t, MeetType Entity t) ->
    LangFiniteSetModel '(t, MeetType Entity t) ->
    LangFiniteSetModel '(MeetType Entity t, t)
langFiniteSetModelJoin seta setb =
    meetValueLangFiniteSetModel
        $ eaMap (fromReadOnlyRejectingChangeLens . entityFiniteSetCombineChangeLens False)
        $ eaPair (langFiniteSetModelMeetValue seta) (langFiniteSetModelMeetValue setb)

langFiniteSetModelAdd :: LangFiniteSetModel '(p, q) -> p -> Action ()
langFiniteSetModelAdd (MkLangFiniteSetModel _ tr set) p =
    actionModelPush set $ pure $ KeyEditInsertReplace (shimToFunction (rangeContra tr) p)

langFiniteSetModelRemove :: LangFiniteSetModel '(p, q) -> p -> Action ()
langFiniteSetModelRemove (MkLangFiniteSetModel te tr set) p =
    actionModelPush set $ pure $ KeyEditDelete $ te $ shimToFunction (rangeContra tr) p

langFiniteSetModelRemoveAll :: LangFiniteSetModel '(BottomType, TopType) -> Action ()
langFiniteSetModelRemoveAll (MkLangFiniteSetModel _ _ set) = actionModelPush set $ pure KeyEditClear

langFiniteSetModelFunctionValue1 ::
    forall p q r. LangFiniteSetModel '(p, q) -> (forall t. (t -> q) -> WROWModel (ListSet t) -> r) -> r
langFiniteSetModelFunctionValue1 (MkLangFiniteSetModel te tr set) call =
    call (shimToFunction $ rangeCo tr)
        $ giveConstraint (contramap te eqEquivalence)
        $ eaMapReadOnlyWhole (setFromList . entitySetToList)
        $ withEntityFiniteSetKey te
        $ eaToReadOnlyWhole set

langFiniteSetModelFunctionValue ::
    forall p q.
    Eq q =>
    LangFiniteSetModel '(p, q) ->
    WROWModel (ListSet q)
langFiniteSetModelFunctionValue (MkLangFiniteSetModel te tr set) =
    eaMapReadOnlyWhole (setFromList . fmap (shimToFunction $ rangeCo tr) . entitySetToList) $ withEntityFiniteSetKey te $ eaToReadOnlyWhole set

langFiniteSetModelMember :: forall a. LangFiniteSetModel '(a, TopType) -> a -> LangWholeModel '(Bool, Bool)
langFiniteSetModelMember (MkLangFiniteSetModel te tr set) val = let
    tval = shimToFunction (rangeContra tr) val
    in wModelToWholeModel $ eaMap (wholeChangeLens knowMaybeLens . finiteSetChangeLens (contramap te eqEquivalence) tval . entityFiniteSetToFiniteSetChangeLens te) set

langFiniteSetModelSingle ::
    forall a. LangFiniteSetModel '(BottomType, MeetType Entity a) -> LangWholeModel '(TopType, a)
langFiniteSetModelSingle set =
    wROWModelToWholeModel
        $ eaMapReadOnlyWhole (fmap meet2 . maybeToKnow . getSingle)
        $ langFiniteSetModelFunctionValue set

langFiniteSetModelCount :: LangFiniteSetModel '(BottomType, a) -> LangWholeModel '(TopType, Natural)
langFiniteSetModelCount (MkLangFiniteSetModel te _ set) =
    wROWModelToWholeModel $ eaMapReadOnlyWhole (Known . olengthNat) $ withEntityFiniteSetKey te $ eaToReadOnlyWhole set

langFiniteSetModelCartesianSum ::
    forall ap aq bp bq.
    LangFiniteSetModel '(ap, aq) ->
    LangFiniteSetModel '(bp, bq) ->
    LangFiniteSetModel '(Either ap bp, Either aq bq)
langFiniteSetModelCartesianSum (MkLangFiniteSetModel tea tra vala) (MkLangFiniteSetModel teb trb valb) =
    MkLangFiniteSetModel (entityFiniteSetSumKey tea teb) (eitherRange tra trb)
        $ eaMap (entityFiniteSetSumChangeLens tea teb)
        $ eaPair vala valb

langFiniteSetModelCartesianProduct ::
    forall ap aq bp bq.
    LangFiniteSetModel '(ap, aq) ->
    LangFiniteSetModel '(bp, bq) ->
    LangFiniteSetModel '((ap, bp), (aq, bq))
langFiniteSetModelCartesianProduct (MkLangFiniteSetModel tea tra vala) (MkLangFiniteSetModel teb trb valb) =
    MkLangFiniteSetModel (entityFiniteSetProductKey tea teb) (pairRange tra trb)
        $ eaMap (fromReadOnlyRejectingChangeLens . entityFiniteSetProductChangeLens tea teb)
        $ eaPair vala valb

langFiniteSetModelToSetModel :: forall p q. LangFiniteSetModel '(p, q) -> LangSetModel p
langFiniteSetModelToSetModel (MkLangFiniteSetModel te tr sval) =
    contramap (shimToFunction $ rangeContra tr) $ MkLangSetModel (contramap te eqEquivalence) $ eaMap (finiteSetFunctionChangeLens . entityFiniteSetToFiniteSetChangeLens te) sval

langFiniteSetModelSetIntersect ::
    forall p q. LangFiniteSetModel '(p, q) -> LangSetModel q -> LangFiniteSetModel '(p, q)
langFiniteSetModelSetIntersect (MkLangFiniteSetModel te tr fsetval) fsetref = let
    MkLangSetModel _ setval = contramap (shimToFunction $ rangeCo tr) fsetref
    in MkLangFiniteSetModel te tr
        $ eaMap (fromReadOnlyRejectingChangeLens . entityFiniteSetIntersectSetChangeLens te)
        $ eaPair fsetval setval

langFiniteSetModelSetDifference ::
    forall p q. LangFiniteSetModel '(p, q) -> LangSetModel q -> LangFiniteSetModel '(p, q)
langFiniteSetModelSetDifference a b = langFiniteSetModelSetIntersect a $ langSetModelComplement b

wholeListFiniteSetChangeLens :: (a -> Entity) -> ChangeLens (WholeUpdate [a]) (EntityFiniteSetUpdate a)
wholeListFiniteSetChangeLens key = withEntityFiniteSetKey key $ isoConvertChangeLens $ MkIsomorphism (entityFiniteSetFromList key) entitySetToList

langListModelToFiniteSetModel ::
    forall a. LangWholeModel '([a], [MeetType Entity a]) -> LangFiniteSetModel '(MeetType Entity a, a)
langListModelToFiniteSetModel model =
    meetValueLangFiniteSetModel
        $ eaMap
            ( wholeListFiniteSetChangeLens meet1
                . unknownValueChangeLens []
                . biSingleChangeLens
                . mapBiWholeChangeLens (fmap $ fmap meet2) id
            )
        $ langWholeModelToBiWholeModel model
