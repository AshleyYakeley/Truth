module Changes.Core.Model.Premodel
    ( PremodelResult (..)
    , Premodel
    , execPremodel
    , reflectingPremodel
    , reflectingPremodelInResource
    , notifyingPremodel
    , mapPremodel
    )
where

import Changes.Core.Edit
import Changes.Core.Import
import Changes.Core.Lens
import Changes.Core.Model.DeferActionT
import Changes.Core.Model.EditContext
import Changes.Core.Model.Reference
import Changes.Core.Read
import Changes.Core.Resource
import Changes.Core.Types

data PremodelResult edit a = MkPremodelResult
    { pmrReference :: Reference edit
    , pmrUpdatesTask :: Task IO ()
    , pmrValue :: a
    }

instance Functor (PremodelResult edit) where
    fmap ab (MkPremodelResult r u v) = MkPremodelResult r u $ ab v

type UpdateReceiver update = NonEmpty update -> EditContext -> IO ()

type Premodel update a =
    Task IO () -> (ResourceContext -> UpdateReceiver update) -> Lifecycle (PremodelResult (UpdateEdit update) a)

execPremodel :: Lifecycle (Premodel update a) -> Premodel update a
execPremodel mpm utask recv = do
    pm <- mpm
    pm utask recv

reflectingPremodel ::
    forall update.
    (IsUpdate update, ApplicableEdit (UpdateEdit update)) =>
    Reference (UpdateEdit update) ->
    Premodel update ()
reflectingPremodel = reflectingPremodelWith False

-- The receiver may update model state and enqueue notifications while the
-- reference is held. External subscribers run the notifications separately.
reflectingPremodelInResource ::
    (IsUpdate update, ApplicableEdit (UpdateEdit update)) =>
    Reference (UpdateEdit update) ->
    Premodel update ()
reflectingPremodelInResource = reflectingPremodelWith True

reflectingPremodelWith ::
    forall update.
    (IsUpdate update, ApplicableEdit (UpdateEdit update)) =>
    Bool ->
    Reference (UpdateEdit update) ->
    Premodel update ()
reflectingPremodelWith inResource (MkResource (trun :: ResourceRunner t) (MkAReference r e ctask)) utask recv = do
    runner <-
        if inResource
            then return $ fmap (\(rc, t) -> (t, recv rc)) $ resourceRunnerWithContext trun
            else do
                deferRR <- deferActionResourceRunner
                let deliver defer updates ec = deferAction defer $ recv emptyResourceContext updates ec
                return $ liftA2 (\t defer -> (t, deliver defer)) trun deferRR
    let
        r' :: Readable (ReaderT (t, UpdateReceiver update) IO) (UpdateReader update)
        r' rt = withReaderT fst $ r rt
        e' ::
            NonEmpty (UpdateEdit update) ->
            ReaderT (t, UpdateReceiver update) IO (Maybe (EditSource -> ReaderT (t, UpdateReceiver update) IO ()))
        e' edits = do
            maction <- withReaderT fst $ e edits
            return
                $ fmap
                    ( \action esrc -> do
                        updates <- editsUpdates (toList edits) r'
                        withReaderT fst $ action esrc
                        deliver <- asks snd
                        for_ (nonEmpty updates) $ \updates' ->
                            liftIO $ deliver updates' $ editSourceContext esrc
                    )
                    maction
        anobj :: AReference (UpdateEdit update) _
        anobj = MkAReference r' e' ctask
        pmrUpdatesTask = utask
        pmrValue = ()
        pmrReference = MkResource runner anobj
        in return MkPremodelResult{..}

notifyingPremodel :: forall a. a -> Premodel (ROWUpdate a) ((a -> IO a) -> IO ())
notifyingPremodel initial pmrUpdatesTask recv = do
    wit <- liftIO newIOWitness
    var <- liftIO $ newMVar initial
    let
        pmrValue :: (a -> IO a) -> IO ()
        pmrValue update = do
            val <-
                modifyMVar var $ \oldval -> do
                    newval <- update oldval
                    return (newval, newval)
            recv emptyResourceContext (pure $ MkReadOnlyUpdate $ MkWholeReaderUpdate val) noEditContext
        pmrReference :: Reference (ConstEdit (WholeReader a))
        pmrReference = mapReference (toReadOnlyChangeLens @(WholeUpdate a)) $ mvarReference wit var (\_ -> False)
    return MkPremodelResult{..}

mapPremodel ::
    forall updateA updateB a.
    ResourceContext ->
    FloatingChangeLens updateA updateB ->
    Premodel updateA a ->
    Premodel updateB a
mapPremodel rc (MkFloatingChangeLens finit rlens) premodel utask recvb = do
    rec (result, recva) <- do
            MkPremodelResult (MkResource (rr :: _ tt) anobjA) updTask val <- premodel utask recva
            liftIO $ do
                r <- runResourceRunner rc rr $ runReaderT $ runFloatInit finit $ refRead anobjA
                let
                    lens = rlens r
                    checkpoint = fmap ($ r) $ floatInitCheckpoint finit
                    recva' urc eas esrc = do
                        ebs <-
                            runResourceRunner urc rr
                                $ runReaderT
                                $ do
                                    liftIO $ for_ checkpoint $ onResourceRollback urc
                                    fmap mconcat $ for (toList eas) $ \ea -> clUpdate lens ea $ refRead anobjA
                        case nonEmpty ebs of
                            Nothing -> return ()
                            Just ebb -> recvb urc ebb esrc
                    objB :: Reference (UpdateEdit updateB)
                    objB = case checkpoint of
                        Nothing -> MkResource rr $ mapAReference lens anobjA
                        Just saveState ->
                            let
                                mapped = contramap snd $ mapAReference lens anobjA
                                edit edits = do
                                    activeRC <- asks fst
                                    liftIO $ onResourceRollback activeRC saveState
                                    refEdit mapped edits
                                in MkResource (resourceRunnerWithContext rr) mapped{refEdit = edit}
                return (MkPremodelResult objB updTask val, recva')
    return result
