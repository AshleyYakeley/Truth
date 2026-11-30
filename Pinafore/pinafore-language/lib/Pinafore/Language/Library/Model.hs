{-# OPTIONS -fno-warn-orphans #-}
{-# LANGUAGE ApplicativeDo #-}

module Pinafore.Language.Library.Model
    ( modelLibSection
    , finiteSetModelGroundType
    , modelOrderGroundType
    )
where

import Import
import Pinafore.Language.Convert
import Pinafore.Language.Library.Convert ()
import Pinafore.Language.Library.Defs
import Pinafore.Language.Library.LibraryModule
import Pinafore.Language.Library.Task ()
import Pinafore.Language.Type
import Pinafore.Language.Value

-- LangModel
modelGroundType :: QGroundType '[] LangModel
modelGroundType = stdSingleGroundType $(iowitness [t|'MkWitKind (SingletonFamily LangModel)|]) "Model"

instance HasQGroundType '[] LangModel where
    qGroundType = modelGroundType

-- WModel
instance
    (HasQType QPolyShim 'Positive t, HasQType QPolyShim 'Negative t) =>
    HasQType QPolyShim 'Positive (WModel (WholeUpdate (Know t)))
    where
    qType = mapPosShimWit (functionToShim "wModelToWholeModel" wModelToWholeModel) qType

instance
    (HasQType QPolyShim 'Positive t, HasQType QPolyShim 'Negative t) =>
    HasQType QPolyShim 'Negative (WModel (WholeUpdate (Know t)))
    where
    qType = mapNegShimWit (functionToShim "langWholeModelToValue" langWholeModelToValue) qType

-- WROWModel
instance HasQType QPolyShim 'Negative a => HasQType QPolyShim 'Negative (WROWModel (Know a)) where
    qType = mapNegShimWit (functionToShim "langWholeModelToReadOnlyValue" langWholeModelToReadOnlyValue) qType

instance HasQType QPolyShim 'Positive a => HasQType QPolyShim 'Positive (WROWModel (Know a)) where
    qType = mapPosShimWit (functionToShim "wROWModelToWholeModel" wROWModelToWholeModel) qType

dynamicWholeModel :: forall p q. ImmutableWholeModel (LangWholeModel '(p, q)) -> LangWholeModel '(p, q)
dynamicWholeModel iwmodel = let
    emptyModel :: WModel (BiWholeUpdate (Know p) (Know q))
    emptyModel = immutableModelToRejectingBiModel empty
    in MutableLangWholeModel
        $ dynamicWModel
        $ immutableWholeModelValue emptyModel
        $ fmap langWholeModelToBiWholeModel iwmodel

-- SetModel
setModelGroundType :: QGroundType '[ContraCCRVariance] LangSetModel
setModelGroundType = stdSingleGroundType $(iowitness [t|'MkWitKind (SingletonFamily LangSetModel)|]) "SetModel"

instance HasQGroundType '[ContraCCRVariance] LangSetModel where
    qGroundType = setModelGroundType

dynamicSetModel :: ImmutableWholeModel (LangSetModel A) -> LangSetModel EnA
dynamicSetModel iwmodel = let
    emptyModel :: WModel (PartialSetUpdate EnA)
    emptyModel = eaMap fromReadOnlyRejectingChangeLens $ MkWModel $ constantModel $ \_ -> False
    in mkLangSetModel
        $ dynamicWModel
        $ immutableWholeModelValue emptyModel
        $ fmap (unLangSetModel . contramap meet2) iwmodel

-- FiniteSetModel
finiteSetModelGroundType :: QGroundType '[ 'RangeCCRVariance] LangFiniteSetModel
finiteSetModelGroundType =
    stdSingleGroundType $(iowitness [t|'MkWitKind (SingletonFamily LangFiniteSetModel)|]) "FiniteSetModel"

instance HasQGroundType '[ 'RangeCCRVariance] LangFiniteSetModel where
    qGroundType = finiteSetModelGroundType

dynamicFiniteSetModel :: ImmutableWholeModel (LangFiniteSetModel '(A, EnA)) -> LangFiniteSetModel '(EnA, A)
dynamicFiniteSetModel iwmodel = withEntityFiniteSetKey (meet1 :: EnA -> Entity) $ let
    emptyModel :: WModel (EntityFiniteSetUpdate EnA)
    emptyModel = eaMap fromReadOnlyRejectingChangeLens $ MkWModel $ constantModel mempty
    in cfmap (coCatRange $ meet2 @(->))
        $ valueLangFiniteSetModel meet1
        $ dynamicWModel
        $ immutableWholeModelValue emptyModel
        $ fmap (langFiniteSetModelValue meet1 . cfmap (contraCatRange $ meet2 @(->))) iwmodel

-- ListModel
listModelGroundType :: QGroundType '[ 'RangeCCRVariance] LangListModel
listModelGroundType = stdSingleGroundType $(iowitness [t|'MkWitKind (SingletonFamily LangListModel)|]) "ListModel"

instance HasQGroundType '[ 'RangeCCRVariance] LangListModel where
    qGroundType = listModelGroundType

dynamicListModel :: forall px py q. ImmutableWholeModel (LangListModel '(px, q)) -> LangListModel '(py, q)
dynamicListModel iwmodel = let
    emptyModel :: WModel (OrderedListUpdate (ROWUpdate q))
    emptyModel = eaMap fromReadOnlyRejectingChangeLens $ MkWModel $ constantModel mempty
    in OrderedLangListModel $ dynamicWModel $ immutableWholeModelValue emptyModel $ fmap langListModelToOrdered iwmodel

-- TextModel
textModelGroundType :: QGroundType '[] LangTextModel
textModelGroundType = stdSingleGroundType $(iowitness [t|'MkWitKind (SingletonFamily LangTextModel)|]) "TextModel"

instance HasQGroundType '[] LangTextModel where
    qGroundType = textModelGroundType

dynamicTextModel :: ImmutableWholeModel LangTextModel -> LangTextModel
dynamicTextModel iwmodel = let
    emptyModel :: WModel (StringUpdate Text)
    emptyModel = eaMap fromReadOnlyRejectingChangeLens $ MkWModel $ constantModel mempty
    in MkLangTextModel $ dynamicWModel $ immutableWholeModelValue emptyModel $ fmap unLangTextModel iwmodel

-- ModelOrder
modelOrderGroundType :: QGroundType '[ContraCCRVariance] LangModelOrder
modelOrderGroundType = stdSingleGroundType $(iowitness [t|'MkWitKind (SingletonFamily LangModelOrder)|]) "ModelOrder"

instance HasQGroundType '[ContraCCRVariance] LangModelOrder where
    qGroundType = modelOrderGroundType

setentity :: LangWholeModel '(A, TopType) -> A -> Action ()
setentity model val = langWholeModelSet model $ Known val

deleteentity :: LangWholeModel '(BottomType, TopType) -> Action ()
deleteentity model = langWholeModelSet model Unknown

getFiniteSetModelList :: LangModelOrder A -> LangFiniteSetModel '(BottomType, A) -> View (LangListModel '(TopType, A))
getFiniteSetModelList order (MkLangFiniteSetModel te r (val :: WModel (EntityFiniteSetUpdate t))) = withEntityFiniteSetKey te
    $ modelOrderUpdateOrder order
    $ \(model :: Model update) uorder -> do
        let
            conv :: t -> A
            conv = shimToFunction $ rangeCo r
            uo :: UpdateOrder (ContextUpdate update (ConstWholeUpdate t))
            uo =
                mapUpdateOrder
                    (liftContextChangeLens $ fromReadOnlyRejectingChangeLens . funcChangeLens (Known . conv))
                    uorder
            rows :: Model (KeyUpdate (EntityFiniteSet t) (ConstWholeUpdate t))
            rows = mapModel (entityFiniteSetKeyChangeLens te) $ unWModel val
            pkSub :: Model (ContextUpdate update (KeyUpdate (EntityFiniteSet t) (ConstWholeUpdate t)))
            pkSub = contextModels model rows
        colSub :: Model (ContextUpdate update (OrderedListUpdate (ConstWholeUpdate t))) <-
            viewFloatMapModel (contextOrderedSetLens uo) pkSub
        return
            $ OrderedLangListModel
            $ eaMap (liftOrderedListChangeLens (constWholeChangeLens conv) . tupleChangeLens SelectContent)
            $ MkWModel colSub

debounceUpdates :: forall a. IsModel a => NominalDiffTime -> a -> a
debounceUpdates t = modelMap $ debounceUpdatesModel t

modelLibSection :: LibraryStuff
modelLibSection =
    headingBDS
        "Models"
        "Models keep track of updates, and will update user interfaces constructed from them when their value changes."
        [ headingBDS
            "Model"
            ""
            [ typeBDS "Model" "" (MkSomeGroundType modelGroundType) []
            , namespaceBDS
                "Model"
                [ addNameInRootBDS
                    $ valBDS "onUpdate" "Do this on every update, during this lifecycle." langModelSubscribe
                , addNameInRootBDS
                    $ valBDS
                        "updatesTask"
                        "A task representing the processing of updates from this model to user interface, etc."
                        langModelUpdatesTask
                , addNameInRootBDS
                    $ valBDS
                        "commitsTask"
                        "A task representing the propagation of changes to the underlying model, which may be done asynchronously."
                        langModelCommitsTask
                ]
            ]
        , headingBDS
            "WholeModel"
            ""
            [ typeBDS
                "WholeModel"
                "A whole model of type `WholeModel {-p,+q}` has a setting type of `p` and a getting type of `q`."
                (MkSomeGroundType wholeModelGroundType)
                []
            , hasSubtypeRelationBDS Verify ""
                $ functionToShim "WholeModel to Model"
                $ langWholeModelToModel @BottomType @TopType
            , namespaceBDS "WholeModel"
                $ applicativeEntries @ImmutableWholeModel
                <> [ valBDS
                        "immut"
                        "Convert a whole model to immutable.\n`immut.WholeModel r = {%r}`"
                        (id :: ImmutableWholeModel A -> ImmutableWholeModel A)
                   , valBDS
                        "coMap"
                        "Map a function on getting a whole model."
                        (coRangeLift :: (A -> B) -> LangWholeModel '(C, A) -> LangWholeModel '(C, B))
                   , valBDS
                        "contraMap"
                        "Map a function on setting a whole model."
                        (contraRangeLift :: (B -> A) -> LangWholeModel '(A, C) -> LangWholeModel '(B, C))
                   , valBDS "maybeLensMap" "Map getter & pushback functions on a whole model."
                        $ maybeLensLangWholeModel @AP @AQ @BP @BQ
                   , valBDS "lensMap" "Map getter & pushback functions on a whole model." $ fLensLangWholeModel @AP @AQ @B
                   , valBDS "toMaybe" "Map known/unknown to `Maybe` for a whole model." $ langToMaybeWholeModel @A @B
                   , valBDS "fromMaybe" "Map `Maybe` to known/unknown for a whole model." $ langFromMaybeWholeModel @A @B
                   , valBDS "product" "Combine whole models." $ langPairWholeModels @AP @AQ @BP @BQ
                   , addNameInRootBDS
                        $ valBDS
                            "unknown"
                            "The unknown whole model, representing missing information."
                            (empty :: ImmutableWholeModel BottomType)
                   , addNameInRootBDS
                        $ valBDS "known" "True if the whole model is known."
                        $ \(val :: WROWModel (Know TopType)) ->
                            (eaMapReadOnlyWhole (Known . isKnown) val :: WROWModel (Know Bool))
                   , addNameInRootBDS
                        $ valBDS
                            "??"
                            "`p ?? q` = `p` if it is known, else `q`."
                            ((<|>) :: ImmutableWholeModel A -> ImmutableWholeModel A -> ImmutableWholeModel A)
                   , addNameInRootBDS
                        $ valBDS "get" "Get a whole model, or `stop` if the whole model is unknown."
                        $ langWholeModelGet @BottomType @A
                   , addNameInRootBDS $ valBDS ":=" "Set a whole model to a value. Stop if failed." setentity
                   , addNameInRootBDS
                        $ valBDS "delete" "Delete a whole model (i.e., make unknown). Stop if failed." deleteentity
                   , valBDS "onUpdate" "Do an action initially and on every update, during this lifecycle."
                        $ langWholeModelSubscribe @A
                   , valBDS "newMem" "Create a new whole model of memory, initially unknown." $ newMemWholeModel @A
                   , valBDS "dynamic" "A `WholeModel` provided by a model." $ dynamicWholeModel @P @Q
                   , valBDS "runEach" "Run actions in model, each in its own lifecycle." $ langRunEachWholeModel @A
                   , valBDS "runEachHere" "Run actions in model, in the current lifecycle." $ langRunEachHereWholeModel @A
                   , valBDS "debounceUpdates" "Defer updates until a gap of this time." $ debounceUpdates @(LangWholeModel '(A, B))
                   ]
            ]
        , headingBDS
            "SetModel"
            "Think of these as \"mutable setoids\". Each contains an Equivalence."
            [ typeBDS "SetModel" "" (MkSomeGroundType setModelGroundType) []
            , hasSubtypeRelationBDS Verify "" $ functionToShim "SetModel to Model" $ langSetModelToModel @BottomType
            , namespaceBDS
                "SetModel"
                [ valBDS
                    "map"
                    "Map a function on a set."
                    (contramap :: (A -> B) -> LangSetModel B -> LangSetModel A)
                , valBDS "equivalence" "The equivalence used for this set." $ langSetModelEquivalence @A
                , valBDS "pure" "Convert a predicate to a set." $ predicateToLangSetModel @A
                , valBDS "entityPredicate" "Convert a predicate model to a set."
                    $ entityPredicateModelToLangSetModel @A
                , valBDS "predicate" "Convert a predicate model to a set." $ predicateModelToLangSetModel @A
                , valBDS "immut" "Convert a set to immutable." $ langSetModelImmutable @A
                , addNameInRootBDS $ valBDS "+=" "Add an entity to a set." $ langSetModelAdd @A
                , addNameInRootBDS $ valBDS "-=" "Remove an entity from a set." $ langSetModelRemove @A
                , addNameInRootBDS
                    $ valBDS "member" "A model of the membership of a value in a set."
                    $ langSetModelMember @A
                , valBDS "empty" "The immutable empty set." $ langSetModelEmpty @TopType
                , valBDS "full" "The immutable full set." $ langSetModelFull @TopType
                , valBDS
                    "not"
                    "Complement of a set. The resulting set can be added to (deleting from the original set) and deleted from (adding to the original set)."
                    $ langSetModelComplement @A
                , addNameInRootBDS
                    $ valBDS
                        "<&>"
                        "Intersection of sets. The resulting set can be added to (adding to both sets), but not deleted from."
                    $ langSetModelIntersect @A
                , addNameInRootBDS
                    $ valBDS
                        "<|>"
                        "Union of sets. The resulting set can be deleted from (deleting from both sets), but not added to."
                    $ langSetModelUnion @A
                , addNameInRootBDS
                    $ valBDS
                        "<\\>"
                        "Difference of sets, everything in the first set but not the second. The resulting set can be added to (adding to the first and deleting from the second), but not deleted from."
                    $ langSetModelDifference @A
                , addNameInRootBDS
                    $ valBDS
                        "<^>"
                        "Symmetric difference of sets, everything in exactly one of the sets. The resulting set will be read-only."
                    $ langSetModelSymmetricDifference @A
                , addNameInRootBDS $ valBDS "<+>" "Cartesian sum of sets." $ langSetModelCartesianSum @A @B
                , addNameInRootBDS
                    $ valBDS "<*>" "Cartesian product of sets. The resulting set will be read-only."
                    $ langSetModelCartesianProduct @A @B
                , valBDS "dynamic" "A `SetModel` provided by a model." dynamicSetModel
                , valBDS "debounceUpdates" "Defer updates until a gap of this time." $ debounceUpdates @(LangSetModel A)
                ]
            ]
        , headingBDS
            "FiniteSetModel"
            ""
            [ typeBDS "FiniteSetModel" "" (MkSomeGroundType finiteSetModelGroundType) []
            , hasSubtypeRelationBDS Verify ""
                $ functionToShim "FiniteSetModel to SetModel"
                $ langFiniteSetModelToSetModel @A @TopType
            , namespaceBDS
                "FiniteSetModel"
                [ valBDS
                    "coMap"
                    "Map a function on getting from a finite set."
                    (coRangeLift :: (A -> B) -> LangFiniteSetModel '(C, A) -> LangFiniteSetModel '(C, B))
                , valBDS
                    "contraMap"
                    "Map a function on setting to and testing a finite set."
                    (contraRangeLift :: (B -> A) -> LangFiniteSetModel '(A, C) -> LangFiniteSetModel '(B, C))
                , valBDS "lookup" "Look up an item by `Entity`." $ langFiniteSetLookup @A
                , valBDS "filter" "Filter a finite set." $ langFiniteSetFilter @AP @AQ
                , valBDS "maybeMap" "Map and filter a function on a finite set." $ langFiniteSetMaybeMap @AP @AQ @B
                , valBDS "collect" "Map and filter a function from a model on a finite set."
                    $ langFiniteSetCollect @AP @AQ @B
                , addNameInRootBDS
                    $ valBDS "<:&>" "Intersect a finite set with any set. The resulting finite set will be read-only."
                    $ langFiniteSetModelSetIntersect @A @B
                , addNameInRootBDS
                    $ valBDS
                        "<:\\>"
                        "Difference of a finite set and any set. The resulting finite set will be read-only."
                    $ langFiniteSetModelSetDifference @A @B
                , addNameInRootBDS
                    $ valBDS
                        "<:&:>"
                        "Intersection of finite sets. The resulting finite set can be added to, but not deleted from."
                    $ langFiniteSetModelMeet @A
                , addNameInRootBDS
                    $ valBDS
                        "<:|:>"
                        "Union of finite sets. The resulting finite set can be deleted from, but not added to."
                    $ langFiniteSetModelJoin @A
                , addNameInRootBDS
                    $ valBDS "<:+:>" "Cartesian sum of finite sets."
                    $ langFiniteSetModelCartesianSum @AP @AQ @BP @BQ
                , addNameInRootBDS
                    $ valBDS "<:*:>" "Cartesian product of finite sets. The resulting finite set will be read-only."
                    $ langFiniteSetModelCartesianProduct @AP @AQ @BP @BQ
                , valBDS
                    "fromList"
                    "Represent a model of a list as a finite set. Changing the set may scramble the order of the list."
                    $ langListModelToFiniteSetModel @A
                , valBDS "single" "The member of a single-member finite set, or unknown."
                    $ langFiniteSetModelSingle @A
                , valBDS "count" "Count of members in a finite set." $ langFiniteSetModelCount @TopType
                , valBDS
                    "clear"
                    "Remove all entities from a finite set."
                    (langFiniteSetModelRemoveAll :: LangFiniteSetModel '(BottomType, TopType) -> Action ())
                , valBDS "toList" "All members of a finite set, by an order." $ finiteSetGetOrdered @A
                , valBDS
                    "getList"
                    "Get all members of a finite set, by an order. \
                    \The resulting `ListModel` will behave more \"list-like\" than `toList.FiniteSetModel`."
                    getFiniteSetModelList
                , valBDS "newMem" "Create a new finite set model of memory, initially empty."
                    $ newMemFiniteSetModel @A
                , valBDS "dynamic" "A `FiniteSetModel` provided by a model." dynamicFiniteSetModel
                , valBDS "debounceUpdates" "Defer updates until a gap of this time." $ debounceUpdates @(LangFiniteSetModel '(A, B))
                ]
            ]
        , headingBDS
            "ListModel"
            ""
            [ typeBDS "ListModel" "" (MkSomeGroundType listModelGroundType) []
            , hasSubtypeRelationBDS TrustMe ""
                $ functionToShim "langListModelToModel"
                $ langListModelToModel @BottomType @TopType
            , hasSubtypeRelationBDS @(LangListModel '(A, A)) @(LangWholeModel '(Vector A, Vector A)) Verify ""
                $ functionToShim "langListModelToWholeModel" langListModelToWholeModel
            , namespaceBDS
                "ListModel"
                [ valBDS "fromWhole" "Represent a whole model as a list model." $ langWholeModelToListModel @A
                , valBDS "getCount" "Get Count of elements in a list model."
                    $ langListModelGetCount @BottomType @TopType
                , valBDS "getItem" "Get an element of a list model." $ langListModelGetItem @BottomType @Q
                , valBDS "insert" "Insert an element in a list model." $ langListModelInsert @P @TopType
                , valBDS "set" "Set an element of a list model." $ langListModelSet @P @TopType
                , valBDS "delete" "Delete an element of a list model." $ langListModelDelete @BottomType @TopType
                , valBDS "clear" "Delete all elements of a list model." $ langListModelClear @BottomType @TopType
                , valBDS "count" "Model of a count of elements in a list model."
                    $ langListModelCountModel @BottomType @TopType
                , valBDS
                    "item"
                    "Get a whole model of a particular item in the list. It will track the item as the list changes. Pass `True` for an existing item, `False` for a point between items."
                    $ langListModelItem @P @Q
                , valBDS "immut" "Convert a list model to immutable." $ langImmutListModel @BottomType @A @TopType
                , valBDS "newMem" "Create a new list model of memory, initially empty." $ newMemListModel @A
                , valBDS "dynamic" "A `ListModel` provided by a model." $ dynamicListModel @BottomType @TopType @A
                , valBDS "debounceUpdates" "Defer updates until a gap of this time." $ debounceUpdates @(LangListModel '(A, B))
                ]
            ]
        , headingBDS
            "TextModel"
            ""
            [ typeBDS "TextModel" "" (MkSomeGroundType textModelGroundType) []
            , hasSubtypeRelationBDS @LangTextModel @(LangWholeModel '(Text, Text)) Verify ""
                $ functionToShim "langTextModelToWholeModel" langTextModelToWholeModel
            , namespaceBDS
                "TextModel"
                [ valBDS "fromWhole" "Represent a whole model as a text model." langWholeModelToTextModel
                , valBDS "getLength" "Get the length of text." langTextModelGetLength
                , valBDS "get" "Get the whole text." langTextModelGet
                , valBDS "set" "Set the whole text." langTextModelSet
                , valBDS "getSection" "Get a (start,length) section of the text." langTextModelGetSection
                , valBDS "setSection" "Set a (start,length) section of the text." langTextModelSetSection
                , valBDS
                    "section"
                    "Create a model of a (start,length) section of a text model. It will track the section as the text changes."
                    langTextModelSection
                , valBDS "newMem" "Create a new text model of memory, initially empty." newMemTextModel
                , valBDS "dynamic" "A `TextModel` provided by a model." dynamicTextModel
                , valBDS "debounceUpdates" "Defer updates until a gap of this time." $ debounceUpdates @LangTextModel
                ]
            ]
        ]
