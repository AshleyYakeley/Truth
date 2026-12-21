module Changes.World.GNOME.GTK.Main
    ( runGTK
    , waitUntilDoneGTK
    , startGTK
    , runSyncInNewContext
    )
where

import Data.IORef

import Changes.World.GNOME.GI
import Import
import Import.GI qualified as GI

runInIdle :: Maybe GI.MainContext -> IO () -> IO ()
runInIdle mmc work = do
    source <- GI.idleSourceNew
    GI.sourceSetPriority source GI.PRIORITY_DEFAULT_IDLE
    GI.sourceSetCallback source $ do
        work
        return GI.SOURCE_REMOVE
    _ <- GI.sourceAttach source $ mmc
    return ()

mainLoop :: Maybe GI.MainContext -> TPieceVar (IO ()) -> TPieceVar () -> IO ()
mainLoop mmc workVar doneVar = do
    exitRef <- newIORef False
    let
        checkExit :: IO () -> IO ()
        checkExit call = do
            mExit <- readIORef exitRef
            case mExit of
                True -> return ()
                False -> call

    _ <- forkIO $ do
        pipe (atomically $ ppPull $ workVar <+++> doneVar) (runInIdle mmc)
        runInIdle mmc $ writeIORef exitRef True
    checkExit $ do
        let
            go :: IO ()
            go = checkExit $ do
                _ <- GI.mainContextIteration mmc True
                go
        go

startGTK :: MonadIO m => LifecycleT m m GVContext
startGTK = do
    threadDoneVar <- liftIO newEmptyMVar
    doneVar <- liftIO $ atomically mkWholeTPieceVar
    context <- liftIO $ do
        exitVar <- newEmptyMVar
        workVar <- atomically mkWholeTPieceVar
        mc <- GI.mainContextDefault
        _ <- forkOS $ do
            ra <- tryExc $ do
                GI.init
                let
                    mmc = Just mc
                mainLoop mmc workVar doneVar
            putMVar threadDoneVar ra
        let
            gvcExit :: Result (Exc IO) () -> IO ()
            gvcExit ra = void $ tryPutMVar exitVar ra

        (ondone, checkdone) <- lifecycleOnAllDone $ gvcExit $ SuccessResult ()
        let
            gvcWaitForExit :: IO (Result (Exc IO) ())
            gvcWaitForExit = do
                checkdone
                readMVar exitVar

            gvcExitOnClosed :: View ()
            gvcExitOnClosed = viewLiftLifecycle ondone

            gvcLock :: SingleThreadLock
            gvcLock = mkSingleThreadLock workVar $ do
                isBound <- isCurrentThreadBound
                if isBound
                    then
                        GI.mainContextIsOwner $ Just mc
                    else return False

            context :: GVContext
            context = MkGVContext{..}

        return context
    lifecycleOnClose $ liftIO $ do
        atomically $ ppMaybePush doneVar ()
        ra <- takeMVar threadDoneVar
        fromResultExc ra
    return context

waitUntilDoneGTK :: GVContext -> IO ()
waitUntilDoneGTK context = do
    ra <- gvcWaitForExit context
    fromResultExc ra

runGTK :: MonadIO m => (GVContext -> LifecycleT m m a) -> LifecycleT m m a
runGTK call = do
    context <- startGTK
    r <- call context
    liftIO $ waitUntilDoneGTK context
    return r

runSyncInNewContext :: forall a. ((GSemiview 'Locked a -> GSemiview 'Locked ()) -> GSemiview 'Locked ()) -> GSemiview 'Locked a
runSyncInNewContext call = do
    context <- GI.mainContextNew
    -- Dispatch the provider's async callbacks without reentering the GTK event loop.
    bracket_
        (GI.mainContextPushThreadDefault $ Just context)
        (GI.mainContextPopThreadDefault $ Just context)
        $ do
            (putResult, task) <- mkTask
            let
                wait :: GSemiview 'Locked a
                wait = do
                    mresult <- taskCheck task
                    case mresult of
                        Just result -> fromResultExc result
                        Nothing -> do
                            _ <- GI.mainContextIteration (Just context) True
                            wait
                putFinish :: GSemiview 'Locked a -> GSemiview 'Locked ()
                putFinish ioa = do
                    result <- tryExc ioa
                    putResult result
            call putFinish
            wait
