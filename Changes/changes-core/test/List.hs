module List
    ( testList
    )
where

import Control.Exception qualified as Exception
import GHC.Conc
import Shapes
import Shapes.Test

import Changes.Core

processorCountRef :: Ref IO Int
processorCountRef = MkRef getNumCapabilities setNumCapabilities

actionModelPush :: WModel update -> NonEmpty (UpdateEdit update) -> Lifecycle ()
actionModelPush model edits = do
    ok <- liftIO $ wModelPush emptyResourceContext model edits
    if ok
        then return ()
        else fail "bad push"

langListModelItem ::
    forall t.
    Bool ->
    SequencePoint ->
    WModel (ListUpdate (WholeUpdate t)) ->
    Lifecycle (WModel (WholeUpdate (Maybe t)))
langListModelItem present i lmodel =
    eaFloatMap emptyResourceContext (changeLensToFloating (bijectionWholeChangeLens id) . listItemLens present i) lmodel

testIssue304 :: TestTree
testIssue304 =
    localOption (mkTimeout 20000000)
        $ testTree "issue-304"
        $ do
            np <- getNumProcessors
            refPutRestore processorCountRef np
                $ for_ [1 .. 5000]
                $ \(i :: Integer) ->
                    runLifecycle $ do
                        ref <- liftIO $ makeMemoryReference mempty $ \_ -> True
                        model <- makeReflectingModel $ convertReference ref
                        let
                            checkRef :: String -> [Int] -> Lifecycle ()
                            checkRef name expected = do
                                foundv <- liftIO $ runResource emptyResourceContext ref $ \aref -> refRead aref ReadWhole
                                let found = toList foundv
                                if found == expected
                                    then return ()
                                    else fail $ "iter #" <> show i <> " " <> name <> ": " <> show found
                            lm :: WModel (ListUpdate (WholeUpdate Int))
                            lm = MkWModel model
                            wm = eaMap (bijectionWholeChangeLens id) lm
                        checkRef "A" []
                        actionModelPush wm $ pure $ MkWholeReaderEdit $ fromList [10, 20, 30]
                        checkRef "B" [10, 20, 30]
                        -- liftIO $ threadDelay 100 -- stops issue
                        im <- langListModelItem False 1 lm
                        checkRef "C" [10, 20, 30]
                        liftIO $ threadDelay 300
                        actionModelPush im $ pure $ MkWholeReaderEdit $ Just 15
                        checkRef "D" [10, 15, 20, 30]
                        liftIO $ taskWait $ modelCommitsTask model

testIssue352 :: TestTree
testIssue352 = localOption (mkTimeout 20000000)
    $ testTree "issue-352"
    $ do
        np <- getNumProcessors
        refPutRestore processorCountRef np
            $ for_ [1 .. 500]
            $ \(i :: Integer) ->
                runLifecycle $ do
                    ref <- liftIO $ makeMemoryReference mempty $ \_ -> True
                    model <- makeReflectingModel $ convertReference ref
                    let
                        checkRef :: String -> [Int] -> Lifecycle ()
                        checkRef name expected = do
                            foundv <- liftIO $ runResource emptyResourceContext ref $ \aref -> refRead aref ReadWhole
                            let found = toList foundv
                            if found == expected
                                then return ()
                                else fail $ "iter #" <> show i <> " " <> name <> ": " <> show found
                        lm :: WModel (ListUpdate (WholeUpdate Int))
                        lm = MkWModel model
                        wm = eaMap (bijectionWholeChangeLens id) lm
                    checkRef "A" []
                    actionModelPush wm $ pure $ MkWholeReaderEdit $ fromList [10, 20, 30]
                    checkRef "B" [10, 20, 30]
                    im <- langListModelItem True 1 lm
                    checkRef "C" [10, 20, 30]
                    actionModelPush lm $ pure $ ListEditInsert 1 12
                    checkRef "D" [10, 12, 20, 30]
                    -- liftIO $ threadDelay 300 -- stops issue
                    actionModelPush im $ pure $ MkWholeReaderEdit $ Just 15
                    checkRef "E" [10, 12, 15, 30]
                    liftIO $ taskWait $ modelCommitsTask model

testItemWithBlockedSubscriber :: TestTree
testItemWithBlockedSubscriber =
    localOption (mkTimeout 20000000) $ testTree "item with blocked subscriber" $ runLifecycle $ do
        ref <- liftIO $ makeMemoryReference (fromList [10, 20, 30 :: Int]) $ \_ -> True
        model <- makeReflectingModel $ convertReference ref
        let lm = MkWModel model
        im <- langListModelItem True 1 lm
        started <- liftIO newEmptyMVar
        release <- liftIO newEmptyMVar
        tunnel $ \tun -> runResource emptyResourceContext model $ \amodel ->
            tun $ aModelSubscribe amodel mempty $ \_ _ _ -> do
                void $ tryPutMVar started ()
                readMVar release
        tunnel $ \tun ->
            finally
                ( tun $ do
                    actionModelPush lm $ pure $ ListEditInsert 1 12
                    liftIO $ takeMVar started
                    item <- liftIO $ wModelRead emptyResourceContext im $ readM ReadWhole
                    liftIO $ assertEqual "item after insert" (Just 20) item
                    actionModelPush im $ pure $ MkWholeReaderEdit $ Just 15
                    items <- liftIO $ runResource emptyResourceContext ref $ \aref -> refRead aref ReadWhole
                    liftIO $ assertEqual "list after item write" [10, 12, 15, 30] $ toList items
                )
                (putMVar release ())

newTestListModel :: Lifecycle (Model (ListUpdate (WholeUpdate Int)))
newTestListModel = do
    ref <- liftIO $ makeMemoryReference (fromList [10, 20, 30 :: Int]) $ const True
    makeReflectingModel $ convertReference ref

readTestList :: Model (ListUpdate (WholeUpdate Int)) -> IO [Int]
readTestList model =
    runResource emptyResourceContext model $ \amodel -> toList <$> readableToSubject (aModelRead amodel)

testAbortedListEdit :: TestTree
testAbortedListEdit = testTree "aborted list edit rolls back item and notifications" $ runLifecycle $ do
    model <- newTestListModel
    im <- langListModelItem True 1 $ MkWModel model
    notification <- liftIO newEmptyMVar
    tunnel $ \tun -> runResource emptyResourceContext model $ \amodel ->
        tun $ aModelSubscribe amodel mempty $ \_ _ _ -> void $ tryPutMVar notification ()
    liftIO $ do
        result <- Exception.try @Exception.IOException
            $ runResourceContext emptyResourceContext model
            $ \rc run amodel -> do
                run $ pushOrFail "insert rejected" noEditSource $ aModelEdit amodel $ pure $ ListEditInsert 1 12
                item <- wModelRead rc im $ readM ReadWhole
                assertEqual "item during transaction" (Just 20) item
                deleted <- wModelPush rc im $ pure $ MkWholeReaderEdit Nothing
                assertEqual "item deletion accepted" True deleted
                fail "abort list edit"
        assertEqual "edit aborted" True $ isLeft (result :: Either Exception.IOException ())
        taskWait $ modelUpdatesTask model
        readTestList model >>= assertEqual "backing list" [10, 20, 30]
        wModelRead emptyResourceContext im (readM ReadWhole) >>= assertEqual "item after rollback" (Just 20)
        tryReadMVar notification >>= assertEqual "aborted edit notifications" Nothing

testUndoWrappedItem :: TestTree
testUndoWrappedItem = testTree "item follows an undo-wrapped list" $ runLifecycle $ do
    model <- newTestListModel
    handler <- liftIO newUndoHandler
    let wrapped = MkWModel $ undoHandlerModel handler model
    im <- langListModelItem True 1 wrapped
    actionModelPush wrapped $ pure $ ListEditInsert 1 12
    actionModelPush im $ pure $ MkWholeReaderEdit $ Just 15
    liftIO $ do
        readTestList model >>= assertEqual "write after insert" [10, 12, 15, 30]
        undoHandlerUndo handler emptyResourceContext noEditSource >>= assertEqual "undo write" True
        undoHandlerUndo handler emptyResourceContext noEditSource >>= assertEqual "undo insert" True
        wModelRead emptyResourceContext im (readM ReadWhole) >>= assertEqual "item after undo" (Just 20)
        undoHandlerRedo handler emptyResourceContext noEditSource >>= assertEqual "redo insert" True
        wModelRead emptyResourceContext im (readM ReadWhole) >>= assertEqual "item after redo" (Just 20)

testItemWithEffectfulLens :: TestTree
testItemWithEffectfulLens =
    localOption (mkTimeout 20000000) $ testTree "item composition keeps effectful updates asynchronous" $ runLifecycle $ do
        model <- newTestListModel
        started <- liftIO newEmptyMVar
        release <- liftIO newEmptyMVar
        let
            slow :: ChangeLens (ListUpdate (WholeUpdate Int)) (ListUpdate (WholeUpdate Int))
            slow =
                MkChangeLens
                    (\sourceRead query -> sourceRead query)
                    (\update _ -> liftIO $ putMVar started () >> readMVar release >> return [update])
                    (\edits _ -> return $ Just edits)
        _ <- eaFloatMap emptyResourceContext (listItemLens True 1 . changeLensToFloating slow) $ MkWModel model
        liftIO
            $ finally
                ( do
                    (pushed, _) <- forkTask $ wModelPush emptyResourceContext (MkWModel model) $ pure $ ListEditInsert 1 12
                    takeMVar started
                    taskWait pushed >>= assertEqual "insert completed while update was blocked" True
                )
                (putMVar release ())

testList :: TestTree
testList =
    testTree
        "list"
        [testIssue304, testIssue352, testItemWithBlockedSubscriber, testAbortedListEdit, testUndoWrappedItem, testItemWithEffectfulLens]
