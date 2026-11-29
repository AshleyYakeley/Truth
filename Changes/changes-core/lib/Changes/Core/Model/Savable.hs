module Changes.Core.Model.Savable
    ( SaveActions (..)
    , saveBufferReference
    )
where

import Changes.Core.Edit
import Changes.Core.Import
import Changes.Core.Model.DeferActionT
import Changes.Core.Model.EditContext
import Changes.Core.Model.Premodel
import Changes.Core.Model.Reference
import Changes.Core.Read
import Changes.Core.Resource
import Changes.Core.Types

data SaveBuffer a = MkSaveBuffer
    { saveBuffer :: a
    , _saveBufferChanged :: Bool
    }

newtype SaveActions
    = MkSaveActions (IO (Maybe (ResourceContext -> EditSource -> IO Bool, ResourceContext -> EditSource -> IO Bool)))

saveBufferReference ::
    forall update.
    (IsUpdate update, FullEdit (UpdateEdit update)) =>
    ResourceContext ->
    Reference (WholeEdit (UpdateSubject update)) ->
    Premodel update SaveActions
saveBufferReference rc objP pmrUpdatesTask update = do
    firstVal <- liftIO $ runResource rc objP $ \anobj -> refRead anobj ReadWhole
    sbVar <- liftIO $ newMVar $ MkSaveBuffer firstVal False
    iow <- liftIO $ newIOWitness
    deferRunner <- deferActionResourceRunner
    let
        saveAction :: ResourceContext -> EditSource -> IO Bool
        saveAction urc esrc =
            runResource urc objP $ \anobj -> do
                MkSaveBuffer buf _ <- mVarRunStateT sbVar get
                maction <- refEdit anobj $ pure $ MkWholeReaderEdit buf
                case maction of
                    Nothing -> return False
                    Just action -> do
                        action esrc
                        mVarRunStateT sbVar $ put $ MkSaveBuffer buf False
                        return True
        revertAction :: ResourceContext -> EditSource -> IO Bool
        revertAction urc esrc = do
            updates <-
                runResource urc objP $ \anobj -> do
                    buf <- refRead anobj ReadWhole
                    edits <- getReplaceEditsFromSubject buf
                    mVarRunStateT sbVar $ do
                        MkSaveBuffer oldbuf _ <- get
                        updates <- editsUpdates edits $ subjectToReadable oldbuf
                        put $ MkSaveBuffer buf False
                        return updates
            for_ (nonEmpty updates) $ \updates' ->
                liftIO $ update urc updates' $ editSourceContext esrc
            return False
        pmrValue :: SaveActions
        pmrValue =
            MkSaveActions $ do
                MkSaveBuffer _ changed <- mVarRunStateT sbVar get
                return
                    $ if changed
                        then Just (saveAction, revertAction)
                        else Nothing
    return
        $ let
            runS :: StateT (SaveBuffer (UpdateSubject update)) IO --> ReaderT _ IO
            runS ma = do
                params <- ask
                liftIO $ mVarRunStateT (fst params) ma
            readC :: Readable (ReaderT _ IO) (UpdateReader update)
            readC rt = runS $ mSubjectToReadable (fmap saveBuffer get) rt
            pushC ::
                NonEmpty (UpdateEdit update) ->
                ReaderT t IO (Maybe (EditSource -> ReaderT _ IO ()))
            pushC edits =
                return
                    $ Just
                    $ \esrc -> do
                        updates <- runS $ do
                            MkSaveBuffer oldbuf _ <- get
                            updates <- editsUpdates (toList edits) $ subjectToReadable oldbuf
                            newbuf <-
                                readableToSubject
                                    $ applyEdits (toList edits)
                                    $ mSubjectToReadable
                                    $ do
                                        MkSaveBuffer currentbuf _ <- get
                                        return currentbuf
                            put $ MkSaveBuffer newbuf True
                            return updates
                        defer <- asks snd
                        for_ (nonEmpty updates) $ \updates' ->
                            liftIO
                                $ deferAction defer
                                $ update emptyResourceContext updates'
                                $ editSourceContext esrc
            pmrReference = MkResource (liftA2 (,) (mvarResourceRunner iow sbVar) deferRunner) $ MkAReference readC pushC mempty
            in MkPremodelResult{..}
