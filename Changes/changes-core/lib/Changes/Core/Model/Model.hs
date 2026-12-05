module Changes.Core.Model.Model
    ( AModel (..)
    , SubscriptionMode (..)
    , aModelSubscribe
    , aModelRead
    , aModelEdit
    , Model
    , modelReference
    , modelUpdatesTask
    , modelCommitsTask
    , makeReflectingModel
    , makeSharedModel
    , modelPremodel
    , sharePremodel
    , floatMapModel
    , mapModel
    , unitModel
    , constantModel
    , modelToReadOnly
    , makeMemoryModel
    , debounceUpdatesModel
    )
where

import Control.Exception.Base (AsyncException)

import Changes.Core.Edit
import Changes.Core.Import
import Changes.Core.Lens
import Changes.Core.Model.EditContext
import Changes.Core.Model.Premodel
import Changes.Core.Model.Reference
import Changes.Core.Read
import Changes.Core.Resource
import Changes.Core.Types

type ModelSubscription update t =
    Task IO () ->
    (ResourceContext -> NonEmpty update -> EditContext -> IO ()) ->
    LifecycleT IO (ReaderT t IO) ()

data SubscriptionMode
    = Asynchronous
    | -- The receiver can run while the source resource is held. Composed models
      -- that need to acquire other resources can use asynchronous delivery.
      InResource

data AModel update (t :: Type) = MkAModel
    { aModelAReference :: AReference (UpdateEdit update) t
    , aModelSubscribeWith :: SubscriptionMode -> ModelSubscription update t
    , aModelUpdatesTask :: Task IO ()
    }

aModelSubscribe :: AModel update t -> ModelSubscription update t
aModelSubscribe amodel = aModelSubscribeWith amodel Asynchronous

aModelRead :: AModel update t -> Readable (ReaderT t IO) (UpdateReader update)
aModelRead amodel = refRead $ aModelAReference amodel

aModelEdit ::
    AModel update t ->
    NonEmpty (UpdateEdit update) ->
    ReaderT t IO (Maybe (EditSource -> ReaderT t IO ()))
aModelEdit = refEdit . aModelAReference

instance Contravariant (AModel update) where
    contramap :: forall a b. (a -> b) -> AModel update b -> AModel update a
    contramap f (MkAModel obj sub utask) = let
        adapt mode task recv = hoist (withReaderT f) $ sub mode task recv
        in MkAModel (contramap f obj) adapt utask

type Model update = Resource (AModel update)

data UpdateStoreEntry update = MkUpdateStoreEntry
    { useUpdate :: ResourceContext -> NonEmpty update -> EditContext -> IO ()
    , useTask :: Task IO ()
    , useLifeState :: LifeState IO
    }

type UpdateStore update = Store (UpdateStoreEntry update)

modelReference :: Model update -> Reference (UpdateEdit update)
modelReference (MkResource rr amodel) = MkResource rr $ aModelAReference amodel

modelUpdatesTask :: Model update -> Task IO ()
modelUpdatesTask (MkResource _ amodel) = aModelUpdatesTask amodel

modelCommitsTask :: Model update -> Task IO ()
modelCommitsTask (MkResource _ amodel) = refCommitTask $ aModelAReference amodel

newtype UpdateQueue update
    = MkUpdateQueue (Endo [(IO Bool, EditContext, NonEmpty update)])
    deriving newtype Semigroup

collapse1 :: (EditContext, NonEmpty update) -> [(EditContext, NonEmpty update)] -> [(EditContext, NonEmpty update)]
collapse1 (esa, ea) ((esb, eb) : bb)
    | esa == esb = (esb, ea <> eb) : bb
collapse1 a bb = a : bb

modelPremodel :: ResourceContext -> Model update -> a -> Premodel update a
modelPremodel rc (MkResource rr amodel) val task recv = do
    hoist (runResourceRunner rc rr . runReaderT) $ aModelSubscribe amodel task recv
    return $ MkPremodelResult (MkResource rr $ aModelAReference amodel) (aModelUpdatesTask amodel) val

makeSharedModel :: forall update a. Premodel update a -> Lifecycle (Model update, a)
makeSharedModel premodel = do
    var :: MVar (UpdateStore update) <- liftIO $ newMVar emptyStore
    let
        updateP :: ResourceContext -> NonEmpty update -> EditContext -> IO ()
        updateP rc updates ectxt = do
            store <- mVarRunStateT var get
            for_ store $ \entry -> useUpdate entry rc updates ectxt
        getTasks :: IO ([Task IO ()])
        getTasks = do
            store <- mVarRunStateT var get
            return $ fmap useTask $ toList store
        utaskP :: Task IO ()
        utaskP = ioTask (fmap mconcat getTasks)
    MkPremodelResult{..} <- premodel utaskP updateP
    MkResource (trunC :: ResourceRunner t) aModelAReference <- return pmrReference
    let
        subscribe :: IO (UpdateStoreEntry update) -> LifecycleT IO (ReaderT t IO) ()
        subscribe makeEntry =
            hoist liftIO $ do
                key <- liftIO $ mVarRunStateT var $ lift makeEntry >>= addStoreStateT
                lifecycleOnClose $ do
                    mentry <-
                        mVarRunStateT var $ do
                            mentry <- lookupStoreStateT key
                            deleteStoreStateT key
                            return mentry
                    for_ mentry $ \entry -> closeLifeState $ useLifeState entry
        aModelSubscribeWith Asynchronous taskC updateC = subscribe $ do
            ((updateAsync, runnertask), ls) <-
                getLifeState
                    $ asyncRunner @(UpdateQueue update) "model-update"
                    $ \(MkUpdateQueue sourcedUpdates) -> do
                        committedUpdates <- for (appEndo sourcedUpdates []) $ \(awaitCommit, ec, updates) -> do
                            committed <- awaitCommit
                            return $ if committed then Just (ec, updates) else Nothing
                        for_ (foldr collapse1 [] $ catMaybes committedUpdates) $ \(ec, updates) ->
                            updateC emptyResourceContext updates ec
            let
                enqueue rc updates ec = afterResourceCommit rc $ \awaitCommit ->
                    updateAsync $ MkUpdateQueue $ Endo ((awaitCommit, ec, updates) :)
            return $ MkUpdateStoreEntry enqueue (runnertask <> taskC) ls
        aModelSubscribeWith InResource taskC updateC = subscribe $ pure $ MkUpdateStoreEntry updateC taskC mempty
        aModelUpdatesTask = pmrUpdatesTask
        child :: Model update
        child = MkResource trunC $ MkAModel{..}
    return (child, pmrValue)

sharePremodel :: forall update a. Premodel update a -> Lifecycle (ResourceContext -> Premodel update a)
sharePremodel uobj = do
    (sub, a) <- makeSharedModel uobj
    return $ \rc -> modelPremodel rc sub a

makeReflectingModel ::
    forall update.
    (IsUpdate update, ApplicableEdit (UpdateEdit update)) =>
    Reference (UpdateEdit update) ->
    Lifecycle (Model update)
makeReflectingModel reference = do
    (sub, ()) <- makeSharedModel $ reflectingPremodelInResource reference
    return sub

floatMapModel ::
    forall updateA updateB.
    ResourceContext ->
    FloatingChangeLens updateA updateB ->
    Model updateA ->
    Lifecycle (Model updateB)
floatMapModel rc lens modelA
    | floatingChangeLensUsesResource lens = floatMapModelInResource rc lens modelA
floatMapModel rc lens modelA = do
    (modelB, ()) <- makeSharedModel $ mapPremodel rc lens $ modelPremodel rc modelA ()
    return modelB

-- Let cheap lens updates take effect within the source's edit when it
-- supports in-resource subscriptions. Notification delivery uses workers.
floatMapModelInResource ::
    ResourceContext ->
    FloatingChangeLens updateA updateB ->
    Model updateA ->
    Lifecycle (Model updateB)
floatMapModelInResource rc lens (MkResource rr amodel) =
    liftIOWithUnlift $ \unlift ->
        -- Initialize and subscribe within one acquisition of the source.
        runResourceRunnerContext rc rr $ \activeRC _ ->
            unlift $ do
                let
                    source task recv = do
                        hoist (runResourceRunner activeRC rr . runReaderT) $ aModelSubscribeWith amodel InResource task recv
                        return $ MkPremodelResult (MkResource rr $ aModelAReference amodel) (aModelUpdatesTask amodel) ()
                (modelB, ()) <- makeSharedModel $ mapPremodel activeRC lens source
                return modelB

mapModel :: forall updateA updateB. ChangeLens updateA updateB -> Model updateA -> Model updateB
mapModel plens (MkResource rr (MkAModel objA subA utaskA)) = let
    objB = mapAReference plens objA
    subB mode utask recvB = let
        recvA rc updatesA ec = do
            updatessB <-
                runResourceRunner rc rr
                    $ runReaderT
                    $ for updatesA
                    $ \updateA -> clUpdate plens updateA (refRead objA)
            case nonEmpty $ mconcat $ toList updatessB of
                Nothing -> return ()
                Just updatesB' -> recvB rc updatesB' ec
        in subA (if changeLensCanUpdateInResource plens then mode else Asynchronous) utask recvA
    in MkResource rr $ MkAModel objB subB utaskA

aReferenceModel :: AReference (UpdateEdit update) () -> Model update
aReferenceModel anobj = MkResource (pure ()) $ MkAModel anobj (\_ _ _ -> return ()) mempty

unitModel :: Model (WholeUpdate ())
unitModel = aReferenceModel $ MkAReference (\ReadWhole -> return ()) (\_ -> return Nothing) mempty

constantModel ::
    forall update.
    SubjectReader (UpdateReader update) =>
    UpdateSubject update ->
    Model (ReadOnlyUpdate update)
constantModel subj = aReferenceModel $ immutableAReference $ subjectToReadable subj

modelToReadOnly :: Model update -> Model (ReadOnlyUpdate update)
modelToReadOnly = mapModel toReadOnlyChangeLens

makeMemoryModel :: forall a. a -> Lifecycle (Model (WholeUpdate a))
makeMemoryModel initial = do
    obj <- liftIO $ makeMemoryReference initial $ \_ -> True
    makeReflectingModel obj

data UpdateState update
    = NoUpdateState
    | SomeUpdateState (NonEmpty update) EditContext POSIXTime (Task IO ())
    | ClosedUpdateState

debounceUpdatesModel :: forall update. NominalDiffTime -> Model update -> Model update
debounceUpdatesModel delay (MkResource runner (MkAModel ref sub utask :: _ t)) = let
    catchLogException :: IO () -> IO ()
    catchLogException iou = catchExc iou $ \exc ->
        case exc of
            _ | Just (_ :: AsyncException) <- fromException exc -> throwExc exc
            _ | Just (_ :: Cancelled) <- fromException exc -> throwExc exc
            _ -> hPutStrLn stderr $ "model update: " <> show exc

    sub' :: SubscriptionMode -> ModelSubscription update t
    sub' InResource taskC updateC = sub InResource taskC updateC
    sub' Asynchronous taskC updateC = do
        var :: MVar (UpdateState update) <- liftIO $ newMVar NoUpdateState
        lifecycleOnClose $ mVarRunStateT var $ put ClosedUpdateState
        let
            runDebounce :: NominalDiffTime -> IO ()
            runDebounce remaining = do
                threadSleep remaining
                mNewRemaining <- mVarRunStateT var $ do
                    updateState <- get
                    case updateState of
                        SomeUpdateState updates ec aged _ -> do
                            newCurrent <- lift getPOSIXTime
                            if newCurrent >= aged
                                then do
                                    put NoUpdateState
                                    lift $ catchLogException $ updateC emptyResourceContext updates ec
                                    return Nothing
                                else return $ Just $ aged - newCurrent
                        _ -> return Nothing
                for_ mNewRemaining runDebounce

            updateC' :: ResourceContext -> NonEmpty update -> EditContext -> IO ()
            updateC' rc updates ec = do
                mVarRunStateT var $ do
                    current <- lift getPOSIXTime
                    let
                        aged = current + delay
                    updateState <- get
                    case updateState of
                        NoUpdateState -> do
                            (debounceTask, _) <- lift $ forkTask $ runDebounce delay
                            put $ SomeUpdateState updates ec aged debounceTask
                            return ()
                        SomeUpdateState vupdates vec _ debounceTask | vec == ec -> put $ SomeUpdateState (vupdates <> updates) vec aged debounceTask
                        SomeUpdateState vupdates vec _ debounceTask -> do
                            lift $ catchLogException $ updateC rc vupdates vec
                            put $ SomeUpdateState updates ec aged debounceTask
                        ClosedUpdateState -> return ()

            trackDebounceTask :: Task IO ()
            trackDebounceTask = ioTask $ do
                mVarRunStateT var $ do
                    updateState <- get
                    case updateState of
                        SomeUpdateState _ _ _ debounceTask -> return debounceTask
                        _ -> return $ pure ()

        sub Asynchronous (trackDebounceTask <> taskC) updateC'
    in MkResource runner $ MkAModel ref sub' utask
