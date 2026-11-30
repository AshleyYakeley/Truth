module Run
    ( runText
    , runFiles
    , runInteractive
    )
where

import Changes.Core
import Pinafore.Main
import Shapes

runText :: Foldable t => LibraryContext -> Bool -> t (Text, [String], [(Text, Text)]) -> IO ()
runText libraryContext fNoRun scripts =
    runWithOptions defaultExecutionOptions
        $ runLifecycle
        $ runView
        $ for_ scripts
        $ \(text, args, implArgs) -> do
            let ?library = libraryContext
            action <- qInterpretScriptTextWithArgs "<input>" text args implArgs
            if fNoRun
                then return ()
                else action

runFiles :: Foldable t => LibraryContext -> Bool -> t (FilePath, [String], [(Text, Text)]) -> IO ()
runFiles libraryContext fNoRun scripts =
    runWithOptions defaultExecutionOptions
        $ runLifecycle
        $ runView
        $ for_ scripts
        $ \(fpath, args, implArgs) -> do
            let ?library = libraryContext
            action <- qInterpretScriptFile fpath args implArgs
            if fNoRun
                then return ()
                else action

runInteractive :: LibraryContext -> IO ()
runInteractive libraryContext =
    runWithOptions defaultExecutionOptions
        $ runLifecycle
        $ runView
        $ do
            let ?library = libraryContext
            qInteract
