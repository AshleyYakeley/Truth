module Changes.Core.Edit.Update where

import Changes.Core.Edit.Edit
import Changes.Core.Edit.FullEdit
import Changes.Core.Import
import Changes.Core.Read

type family UpdateEdit (update :: Type) :: Type

class IsUpdate (update :: Type) where
    editUpdates ::
        forall m.
        MonadIO m =>
        UpdateEdit update ->
        Readable m (UpdateReader update) -> -- before the edit
        m [update]

-- | Convert a batch, reading each edit against the state left by preceding edits.
editsUpdates ::
    forall update m.
    (IsUpdate update, ApplicableEdit (UpdateEdit update), MonadIO m) =>
    [UpdateEdit update] ->
    Readable m (UpdateReader update) ->
    m [update]
editsUpdates [] _ = return []
editsUpdates (edit : edits) mr = do
    updates <- editUpdates edit mr
    rest <- editsUpdates edits $ applyEdit edit mr
    return $ updates ++ rest

type UpdateReader update = EditReader (UpdateEdit update)

type UpdateSubject update = ReaderSubject (UpdateReader update)

class IsUpdate update => IsEditUpdate update where
    updateEdit :: update -> UpdateEdit update

newtype EditUpdate edit
    = MkEditUpdate edit
    deriving newtype (Eq, Countable, Searchable)

instance Finite edit => Finite (EditUpdate edit) where
    allValues = fmap MkEditUpdate allValues

deriving newtype instance Empty edit => Subsingular (EditUpdate edit)

deriving newtype instance Empty edit => Empty (EditUpdate edit)

instance Show edit => Show (EditUpdate edit) where
    show (MkEditUpdate edit) = show edit

type instance UpdateEdit (EditUpdate edit) = edit

instance IsUpdate (EditUpdate edit) where
    editUpdates edit _ = return [MkEditUpdate edit]

instance IsEditUpdate (EditUpdate edit) where
    updateEdit (MkEditUpdate edit) = edit

class FullUpdate update where
    -- | Updates do not have to be precise, only comprehensive
    replaceUpdate ::
        forall m.
        MonadIO m =>
        Readable m (UpdateReader update) ->
        (update -> m ()) ->
        m ()

getReplaceUpdates ::
    forall m update.
    (FullUpdate update, MonadIO m) =>
    Readable m (UpdateReader update) ->
    m [update]
getReplaceUpdates mr = execWriterT $ replaceUpdate (hoistReadable lift mr) $ tell . pure

getReplaceUpdatesFromSubject ::
    forall m update.
    (SubjectReader (UpdateReader update), FullUpdate update, MonadIO m) =>
    UpdateSubject update ->
    m [update]
getReplaceUpdatesFromSubject subj = getReplaceUpdates $ subjectToReadable subj

instance FullEdit edit => FullUpdate (EditUpdate edit) where
    replaceUpdate rd pushUpdate = replaceEdit rd $ pushUpdate . MkEditUpdate
