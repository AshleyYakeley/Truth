module Changes.Core.Lens.Floating
    ( FloatInit (ReadFloatInit, NoFloatInit)
    , runFloatInit
    , mapFloatInit
    , mapFFloatInit
    , checkpointFloatInit
    , floatInitCheckpoint
    , ExpFloatingChangeLens (..)
    , composeExpFloatingChangeLens
    , LinearFloatingChangeLens
    , changeLensToExpFloating
    , FloatingChangeLens (..)
    , expToFloatingChangeLens
    , runFloatingChangeLens
    , changeLensToFloating
    , floatingChangeLensUsesResource
    , floatingToMaybeChangeLens
    , floatingToDiscardingChangeLens
    , floatLift
    )
where

import Changes.Core.Edit.Update
import Changes.Core.Import
import Changes.Core.Lens.Lens
import Changes.Core.Read

data FloatInit reader r where
    ReadFloatInitWith ::
        forall reader r.
        Maybe (r -> IO (IO ())) ->
        (forall m. MonadIO m => Readable m reader -> m r) ->
        FloatInit reader r
    NoFloatInit :: forall reader r. r -> FloatInit reader r

pattern ReadFloatInit :: forall reader r. (forall m. MonadIO m => Readable m reader -> m r) -> FloatInit reader r
pattern ReadFloatInit initialise <- ReadFloatInitWith _ initialise
    where
        ReadFloatInit initialise = ReadFloatInitWith Nothing initialise

{-# COMPLETE ReadFloatInit, NoFloatInit #-}

runFloatInit :: forall reader r. FloatInit reader r -> forall m. MonadIO m => Readable m reader -> m r
runFloatInit (ReadFloatInit finit) = finit
runFloatInit (NoFloatInit r) = \_ -> return r

mapFloatInit :: ReadFunction readerB readerA -> FloatInit readerA r -> FloatInit readerB r
mapFloatInit _ (NoFloatInit r) = NoFloatInit r
mapFloatInit rf (ReadFloatInitWith inResource i) = ReadFloatInitWith inResource $ \mr -> i $ rf mr

mapFFloatInit :: MonadInner f => ReadFunctionF f readerB readerA -> FloatInit readerA r -> FloatInit readerB (f r)
mapFFloatInit rf finit = ReadFloatInit $ \mr -> unComposeInner $ runFloatInit finit $ rf mr

checkpointFloatInit :: (r -> IO (IO ())) -> FloatInit rd r -> FloatInit rd r
checkpointFloatInit checkpoint (ReadFloatInit initialise) = ReadFloatInitWith (Just checkpoint) initialise
checkpointFloatInit _ finit@(NoFloatInit _) = finit

floatInitCheckpoint :: FloatInit rd r -> Maybe (r -> IO (IO ()))
floatInitCheckpoint (ReadFloatInitWith checkpoint _) = checkpoint
floatInitCheckpoint (NoFloatInit _) = Nothing

clearFloatCheckpoint :: FloatInit rd r -> FloatInit rd r
clearFloatCheckpoint (ReadFloatInit initialise) = ReadFloatInit initialise
clearFloatCheckpoint finit@(NoFloatInit _) = finit

type ExpFloatingChangeLens :: Linearity -> Type -> Type -> Type -> Type
data ExpFloatingChangeLens lin r updateA updateB
    = MkExpFloatingChangeLens
        (FloatInit (UpdateReader updateA) r)
        (r -> GenChangeLens lin updateA updateB)

composeExpFloatingChangeLens ::
    forall lin rAB rBC updateA updateB updateC.
    IsLinearity lin =>
    ExpFloatingChangeLens lin rBC updateB updateC ->
    ExpFloatingChangeLens lin rAB updateA updateB ->
    ExpFloatingChangeLens lin (rAB, rBC) updateA updateC
composeExpFloatingChangeLens (MkExpFloatingChangeLens initBC rlensBC) (MkExpFloatingChangeLens initAB rlensAB) = let
    initAC :: FloatInit (UpdateReader updateA) (rAB, rBC)
    initAC =
        case (initAB, initBC) of
            (NoFloatInit rab, NoFloatInit rbc) -> NoFloatInit (rab, rbc)
            _ ->
                ReadFloatInitWith checkpoint $ \rda -> do
                    rab <- runFloatInit initAB rda
                    rbc <- runFloatInit initBC $ clRead (rlensAB rab) rda
                    return (rab, rbc)
    checkpoint = case (initAB, initBC) of
        (NoFloatInit rab, _) | changeLensCanUpdateInResource (rlensAB rab) -> (. snd) <$> floatInitCheckpoint initBC
        (_, NoFloatInit rbc) | changeLensCanUpdateInResource (rlensBC rbc) -> (. fst) <$> floatInitCheckpoint initAB
        _ -> Nothing
    rlensAC :: (rAB, rBC) -> GenChangeLens lin updateA updateC
    rlensAC (rab, rbc) = rlensBC rbc . rlensAB rab
    in MkExpFloatingChangeLens initAC rlensAC

type LinearFloatingChangeLens = ExpFloatingChangeLens 'Linear

changeLensToExpFloating :: GenChangeLens lin updateA updateB -> ExpFloatingChangeLens lin () updateA updateB
changeLensToExpFloating lens = MkExpFloatingChangeLens (NoFloatInit ()) $ \_ -> lens

type FloatingChangeLens :: Type -> Type -> Type
data FloatingChangeLens updateA updateB = forall r. MkFloatingChangeLens
    { fclInit :: FloatInit (UpdateReader updateA) r
    , fclLens :: r -> ChangeLens updateA updateB
    }

expToFloatingChangeLens ::
    IsLinearity lin => ExpFloatingChangeLens lin r updateA updateB -> FloatingChangeLens updateA updateB
expToFloatingChangeLens (MkExpFloatingChangeLens finit rlens) =
    MkFloatingChangeLens finit $ \r -> linearToChangeLens $ rlens r

changeLensToFloating :: ChangeLens updateA updateB -> FloatingChangeLens updateA updateB
changeLensToFloating lens = MkFloatingChangeLens (NoFloatInit ()) $ \_ -> lens

floatingChangeLensUsesResource :: FloatingChangeLens updateA updateB -> Bool
floatingChangeLensUsesResource (MkFloatingChangeLens finit _) = isJust $ floatInitCheckpoint finit

floatingToMaybeChangeLens :: FloatingChangeLens updateA updateB -> Maybe (ChangeLens updateA updateB)
floatingToMaybeChangeLens (MkFloatingChangeLens (NoFloatInit r) f) = Just $ f r
floatingToMaybeChangeLens _ = Nothing

floatingToDiscardingChangeLens ::
    forall updateA updateB. FloatingChangeLens updateA updateB -> ChangeLens updateA updateB
floatingToDiscardingChangeLens (MkFloatingChangeLens (NoFloatInit r) rlens) = rlens r
floatingToDiscardingChangeLens (MkFloatingChangeLens (ReadFloatInit finit) rlens) = let
    g :: ReadFunction (UpdateReader updateA) (UpdateReader updateB)
    g mr rt = do
        r <- finit mr
        clRead (rlens r) mr rt
    u ::
        forall m.
        MonadIO m =>
        updateA ->
        Readable m (UpdateReader updateA) ->
        m [updateB]
    u upd mr = do
        r <- finit mr
        clUpdate (rlens r) upd mr
    pe ::
        forall m.
        MonadIO m =>
        [UpdateEdit updateB] ->
        Readable m (UpdateReader updateA) ->
        m (Maybe [UpdateEdit updateA])
    pe edits mr = do
        r <- finit mr
        clPutEdits (rlens r) edits mr
    in MkChangeLens g u pe

runFloatingChangeLens ::
    forall updateA updateB. IO (FloatingChangeLens updateA updateB) -> FloatingChangeLens updateA updateB
runFloatingChangeLens iol = let
    fclInit :: FloatInit (UpdateReader updateA) (ChangeLens updateA updateB)
    fclInit =
        ReadFloatInit $ \mr -> do
            MkFloatingChangeLens finit rlens <- liftIO iol
            r <- runFloatInit finit mr
            return $ rlens r
    in MkFloatingChangeLens fclInit id

floatLift ::
    ReadFunction (UpdateReader updateC) (UpdateReader updateA) ->
    (ChangeLens updateA updateB -> ChangeLens updateC updateD) ->
    FloatingChangeLens updateA updateB ->
    FloatingChangeLens updateC updateD
floatLift rf mappl (MkFloatingChangeLens finit rlens) =
    MkFloatingChangeLens (mapFloatInit rf finit) $ \r -> mappl $ rlens r

instance Category FloatingChangeLens where
    id :: forall update. FloatingChangeLens update update
    id = changeLensToFloating id
    (.) ::
        forall updateA updateB updateC.
        FloatingChangeLens updateB updateC ->
        FloatingChangeLens updateA updateB ->
        FloatingChangeLens updateA updateC
    lensBC . MkFloatingChangeLens initAB rlensAB
        | Just plensBC <- floatingToMaybeChangeLens lensBC =
            MkFloatingChangeLens (if changeLensCanUpdateInResource plensBC then initAB else clearFloatCheckpoint initAB)
                $ \r -> plensBC . rlensAB r
    MkFloatingChangeLens initBC rlensBC . lensAB
        | Just plensAB <- floatingToMaybeChangeLens lensAB =
            let
                finit = if changeLensCanUpdateInResource plensAB then initBC else clearFloatCheckpoint initBC
                in MkFloatingChangeLens (mapFloatInit (clRead plensAB) finit) $ \r -> rlensBC r . plensAB
    MkFloatingChangeLens initBC rlensBC . MkFloatingChangeLens initAB rlensAB = let
        initAC =
            ReadFloatInit $ \mr -> do
                r1 <- runFloatInit initAB mr
                r2 <- runFloatInit initBC $ clRead (rlensAB r1) mr
                return (r1, r2)
        rlensAC (r1, r2) = rlensBC r2 . rlensAB r1
        in MkFloatingChangeLens initAC rlensAC
