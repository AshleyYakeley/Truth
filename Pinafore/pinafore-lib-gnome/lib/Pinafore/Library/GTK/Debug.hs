module Pinafore.Library.GTK.Debug
    ( gtkDebugStuff
    )
where

import Changes.Core
import Changes.World.GNOME.GTK
import Pinafore.API
import Shapes

import Pinafore.Library.GTK.Context
import Pinafore.Library.GTK.Window ()

ignoreGError :: IO () -> IO ()
ignoreGError io = catch io $ \(_ :: GError) -> return ()

ignoreUpdateException :: forall update. WModel update -> WModel update
ignoreUpdateException (MkWModel (MkResource rr amodel)) = let
    subscribe Asynchronous task recv =
        aModelSubscribe amodel task $ \rc updates ec -> ignoreGError $ recv rc updates ec
    subscribe InResource task recv = aModelSubscribeWith amodel InResource task recv
    in MkWModel $ MkResource rr $ amodel{aModelSubscribeWith = subscribe}

debugIgnoreUpdateUIExceptions :: LangWholeModel '(P, Q) -> LangWholeModel '(P, Q)
debugIgnoreUpdateUIExceptions ref = runIdentity $ langWholeModelMapModel (Identity . ignoreUpdateException) ref

gtkLock :: LangContext -> Action A -> Action A
gtkLock lc = actionHoistView $ \va -> runLangContext lc $ gvRunLocked $ gvRunUnlocked $ gvLiftView va

gtkDebugStuff :: LibraryStuff
gtkDebugStuff =
    headingBDS "GTK.Debug" "Functions for GTK debugging."
        $ pure
        $ namespaceBDS
            "GTK.Debug"
            [ valBDS "ignoreUpdateUIExceptions" "Drop exceptions from updates" debugIgnoreUpdateUIExceptions
            , valBDS "windowInfo" "Get window contents information" windowInfoText
            , valBDS "lock" "Lock GTK" gtkLock
            ]
