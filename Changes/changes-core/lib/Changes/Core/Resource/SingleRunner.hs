module Changes.Core.Resource.SingleRunner
    ( SingleRunner (GetRunnerContext)
    , ResourceTransaction
    , onTransactionRollback
    , onTransactionCommit
    , mkSingleRunner
    , mkTransactionalSingleRunner
    , singleRunnerTransaction
    , runSingleRunner
    )
where

import Control.Exception qualified as Exception
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)

import Changes.Core.Import

data ResourceTransaction = MkResourceTransaction (IORef ([IO ()], [IO ()])) (MVar Bool)

onTransactionRollback :: ResourceTransaction -> IO () -> IO ()
onTransactionRollback (MkResourceTransaction actions _) action =
    modifyIORef' actions $ \(rollback, commit) -> (action : rollback, commit)

onTransactionCommit :: ResourceTransaction -> (IO Bool -> IO ()) -> IO ()
onTransactionCommit (MkResourceTransaction actions complete) enqueue =
    modifyIORef' actions $ \(rollback, commit) -> (rollback, enqueue (readMVar complete) : commit)

data RunnerTransaction
    = NoTransaction
    | NewTransaction
    | ActiveTransaction ResourceTransaction

data SingleRunner (t :: Type) where
    GetRunnerContext :: SingleRunner [Some SingleRunner]
    MkSingleRunner :: IOWitness t -> WithT IO t -> RunnerTransaction -> SingleRunner t

instance TestEquality SingleRunner where
    testEquality GetRunnerContext GetRunnerContext = Just Refl
    testEquality (MkSingleRunner wa _ _) (MkSingleRunner wb _ _) = testEquality wa wb
    testEquality _ _ = Nothing

instance TestOrder SingleRunner where
    testCompare GetRunnerContext GetRunnerContext = WEQ
    testCompare GetRunnerContext _ = WLT
    testCompare _ GetRunnerContext = WGT
    testCompare (MkSingleRunner wa _ _) (MkSingleRunner wb _ _) = testCompare wa wb

mkSingleRunner ::
    forall (t :: Type).
    IOWitness t ->
    With IO t ->
    SingleRunner t
mkSingleRunner wit ww = MkSingleRunner wit (MkWithT ww) NoTransaction

mkTransactionalSingleRunner :: IOWitness t -> With IO t -> SingleRunner t
mkTransactionalSingleRunner wit ww = MkSingleRunner wit (MkWithT ww) NewTransaction

fetchInSomeList :: TestEquality w => [Some w] -> w t -> Maybe (w t, w t -> [Some w])
fetchInSomeList [] _ = Nothing
fetchInSomeList (MkSome it : aa) wt
    | Just Refl <- testEquality it wt = Just (it, \it' -> MkSome it' : aa)
fetchInSomeList (a : aa) wt = do
    (it, f) <- fetchInSomeList aa wt
    return (it, \it' -> a : f it')

singleRunnerTransaction :: [Some SingleRunner] -> SingleRunner t -> Maybe ResourceTransaction
singleRunnerTransaction rr sr = do
    (MkSingleRunner _ _ (ActiveTransaction transaction), _) <- fetchInSomeList rr sr
    return transaction

runSingleRunner ::
    forall t r.
    [Some SingleRunner] ->
    SingleRunner t ->
    ([Some SingleRunner] -> t -> IO r) ->
    IO r
runSingleRunner rr GetRunnerContext call = call rr rr
runSingleRunner rr sr@(MkSingleRunner wit ownRun kind) call =
    case fetchInSomeList rr sr of
        Just (MkSingleRunner _ activeRun transaction, replace) ->
            unWithT (liftIOWithT activeRun) $ \t -> call (replace $ MkSingleRunner wit (pure t) transaction) t
        _ -> case kind of
            NewTransaction -> Exception.mask $ \restore -> do
                actions <- newIORef ([], [])
                complete <- newEmptyMVar
                let
                    transaction = ActiveTransaction $ MkResourceTransaction actions complete
                    run t = do
                        result <- restore $ call (MkSome (MkSingleRunner wit (pure t) transaction) : rr) t
                        -- Keep enqueuing ordered by the source lock. Workers wait
                        -- for the actual commit before delivering these updates.
                        readIORef actions >>= sequence_ . reverse . snd
                        return result
                result <-
                    (unWithT (liftIOWithT ownRun) $ \t -> run t `Exception.onException` (readIORef actions >>= sequence_ . fst))
                        `Exception.onException` putMVar complete False
                putMVar complete True
                return result
            _ ->
                unWithT (liftIOWithT ownRun) $ \t -> call (MkSome (MkSingleRunner wit (pure t) kind) : rr) t
