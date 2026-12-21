module Changes.World.GNOME.GI.GView.Context
    ( GVContext (..)
    )
where

import Import

data GVContext = MkGVContext
    { gvcLock :: SingleThreadLock
    , gvcExit :: Result (Exc IO) () -> IO ()
    , gvcWaitForExit :: IO (Result (Exc IO) ())
    , gvcExitOnClosed :: View ()
    }

instance IsLock GVContext where
    runLockedIO gvc = runLockedIO $ gvcLock gvc
    runUnlockedIO gvc = runUnlockedIO $ gvcLock gvc
