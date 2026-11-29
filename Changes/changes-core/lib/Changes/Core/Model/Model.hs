module Changes.Core.Model.Model
    ( AModel (..)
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

data AModel update (t :: Type) = MkAModel
    { aModelAReference :: AReference (UpdateEdit update) t
    , aModelSubscribe ::
        Task IO () ->
        (ResourceContext -> NonEmpty update -> EditContext -> IO ()) ->
        LifecycleT IO (ReaderT t IO) ()
    , aModelUpdatesTask :: Task IO ()
    }

aModelRead :: AModel update t -> Readable (ReaderT t IO) (UpdateReader update)
aModelRead amodel = refRead $ aModelAReference amodel

aModelEdit ::
    AModel update t ->
    NonEmpty (UpdateEdit update) ->
    ReaderT t IO (Maybe (EditSource -> ReaderT t IO ()))
aModelEdit = refEdit . aModelAReference

instance Contravariant (AModel update) where
    contramap :: forall a b. (a -> b) -> AModel update b -> AModel update a
    contramap f (MkAModel obj1 sub1 utask) = let
        obj2 = contramap f obj1
        sub2 task recv = hoist (withReaderT f) $ sub1 task recv
        in MkAModel obj2 sub2 utask

type Model update = Resource (AModel update)

data UpdateStoreEntry update = MkUpdateStoreEntry
    { useUpdate :: NonEmpty update -> EditContext -> IO ()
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
    = MkUpdateQueue [(EditContext, NonEmpty update)]

collapse1 :: (EditContext, NonEmpty update) -> [(EditContext, NonEmpty update)] -> [(EditContext, NonEmpty update)]
collapse1 (esa, ea) ((esb, eb) : bb)
    | esa == esb = (esb, ea <> eb) : bb
collapse1 a bb = a : bb

collapse :: [(EditContext, NonEmpty update)] -> [(EditContext, NonEmpty update)] -> [(EditContext, NonEmpty update)]
collapse [] bb = bb
collapse [a] bb = collapse1 a bb
collapse (a : aa) bb = a : collapse aa bb

instance Semigroup (UpdateQueue update) where
    MkUpdateQueue aa <> MkUpdateQueue bb = MkUpdateQueue $ collapse aa bb

singleUpdateQueue :: NonEmpty update -> EditContext -> UpdateQueue update
singleUpdateQueue updates ec = MkUpdateQueue $ pure (ec, updates)

modelPremodel :: ResourceContext -> Model update -> a -> Premodel update a
modelPremodel rc (MkResource rr MkAModel{..}) val update utask = do
    hoist (runResourceRunner rc rr . runReaderT) $ aModelSubscribe update utask
    return $ MkPremodelResult (MkResource rr aModelAReference) aModelUpdatesTask val

makeSharedModel :: forall update a. Premodel update a -> Lifecycle (Model update, a)
makeSharedModel premodel = do
    var :: MVar (UpdateStore update) <- liftIO $ newMVar emptyStore
    let
        updateP :: ResourceContext -> NonEmpty update -> EditContext -> IO ()
        updateP _ updates ectxt = do
            store <- mVarRunStateT var get
            for_ store $ \entry -> useUpdate entry updates ectxt
        getTasks :: IO ([Task IO ()])
        getTasks = do
            store <- mVarRunStateT var get
            return $ fmap useTask $ toList store
        utaskP :: Task IO ()
        utaskP = ioTask (fmap mconcat getTasks)
    MkPremodelResult{..} <- premodel utaskP updateP
    MkResource (trunC :: ResourceRunner t) aModelAReference <- return pmrReference
    let
        aModelSubscribe ::
            Task IO () ->
            (ResourceContext -> NonEmpty update -> EditContext -> IO ()) ->
            LifecycleT IO (ReaderT t IO) ()
        aModelSubscribe taskC updateC =
            hoist liftIO $ do
                key <-
                    liftIO
                        $ mVarRunStateT var
                        $ do
                            ((updateAsync, runnertask), useLifeState) <-
                                lift
                                    $ getLifeState
                                    $ asyncRunner @(UpdateQueue update) "model-update"
                                    $ \(MkUpdateQueue sourcedupdates) ->
                                        for_ sourcedupdates $ \(ec, updates) -> updateC emptyResourceContext updates ec
                            let
                                useUpdate updates ectxt = updateAsync $ singleUpdateQueue updates ectxt
                                useTask = runnertask <> taskC
                            addStoreStateT $ MkUpdateStoreEntry{..}
                lifecycleOnClose $ do
                    mentry <-
                        mVarRunStateT var $ do
                            mentry <- lookupStoreStateT key
                            deleteStoreStateT key
                            return mentry
                    for_ mentry $ \entry -> closeLifeState $ useLifeState entry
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
    (sub, ()) <- makeSharedModel $ reflectingPremodel reference
    return sub

floatMapModel ::
    forall updateA updateB.
    ResourceContext ->
    FloatingChangeLens updateA updateB ->
    Model updateA ->
    Lifecycle (Model updateB)
floatMapModel rc lens modelA = do
    (modelB, ()) <- makeSharedModel $ mapPremodel rc lens $ modelPremodel rc modelA ()
    return modelB

mapModel :: forall updateA updateB. ChangeLens updateA updateB -> Model updateA -> Model updateB
mapModel plens (MkResource rr (MkAModel objA subA utaskA)) = let
    objB = mapAReference plens objA
    subB utask recvB = let
        recvA rc updatesA ec = do
            updatessB <-
                runResourceRunner rc rr
                    $ runReaderT
                    $ for updatesA
                    $ \updateA -> clUpdate plens updateA (refRead objA)
            case nonEmpty $ mconcat $ toList updatessB of
                Nothing -> return ()
                Just updatesB' -> recvB rc updatesB' ec
        in subA utask recvA
    in MkResource rr $ MkAModel objB subB utaskA

aReferenceModel :: AReference (UpdateEdit update) () -> Model update
aReferenceModel anobj =
    MkResource (pure ()) $ MkAModel anobj (\_ _ -> return ()) mempty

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

    sub' ::
        Task IO () ->
        (ResourceContext -> NonEmpty update -> EditContext -> IO ()) ->
        LifecycleT IO (ReaderT t IO) ()
    sub' taskC updateC = do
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

        sub (trackDebounceTask <> taskC) updateC'
    in MkResource runner $ MkAModel ref sub' utask
