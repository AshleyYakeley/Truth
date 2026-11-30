module Pinafore.Main
    ( processorCountRef
    , ProcessorCount (..)
    , ExecutionOptions (..)
    , defaultExecutionOptions
    , RunWithOptions (..)
    , LibraryContext
    , module Pinafore.Context
    , createLoadModule
    , createLibraryContext
    , pinaforeLibrary
    , sqliteQDumpTable
    , qInterpretTextAtType
    , qInterpretScriptText
    , qInterpretScriptTextWithArgs
    , qInterpretScriptFile
    , qInteractHandles
    , qInteract
    , module Pinafore.Language.Packages
    )
where

import GHC.Conc
import Pinafore.Storage
import System.FilePath

import Import
import Pinafore.Context
import Pinafore.Language
import Pinafore.Language.Expression
import Pinafore.Language.Packages
import Pinafore.Language.Type

class RunWithOptions a where
    runWithOptions :: a -> IO --> IO

instance RunWithOptions () where
    runWithOptions () = id

instance RunWithOptions a => RunWithOptions (Maybe a) where
    runWithOptions Nothing = id
    runWithOptions (Just a) = runWithOptions a

processorCountRef :: Ref IO Int
processorCountRef = MkRef getNumCapabilities setNumCapabilities

data ProcessorCount
    = SpecificProcessorCount Int
    | AllProcessorCount

instance RunWithOptions ProcessorCount where
    runWithOptions pc mr = do
        nc <-
            case pc of
                AllProcessorCount -> getNumProcessors
                SpecificProcessorCount i -> return i
        refPutRestore processorCountRef nc mr

data ExecutionOptions = MkExecutionOptions
    { eoProcessorCount :: Maybe ProcessorCount
    }

instance RunWithOptions ExecutionOptions where
    runWithOptions MkExecutionOptions{..} = runWithOptions eoProcessorCount

defaultProcessorCountINTERNAL :: Maybe ProcessorCount
defaultProcessorCountINTERNAL = Nothing

defaultExecutionOptions :: ExecutionOptions
defaultExecutionOptions = MkExecutionOptions{eoProcessorCount = defaultProcessorCountINTERNAL}

createLoadModule :: Packages -> LoadModule
createLoadModule MkPackages{..} = let
    libLoadModule :: LoadModule
    libLoadModule = libraryLoadModule packageLibraryModules
    dirLoadModule :: LoadModule
    dirLoadModule = mconcat $ fmap directoryLoadModule packageIncludeDirs
    in libLoadModule <> dirLoadModule

createLibraryContext :: Packages -> LibraryContext
createLibraryContext packages = mkLibraryContext $ createLoadModule packages

sqliteQDumpTable :: FilePath -> IO ()
sqliteQDumpTable dirpath = do
    MkAllFor tables <- sqliteTableGetEntireDatabase emptyResourceContext $ dirpath </> "tables.sqlite3"
    let
        littable :: [(Entity, Literal)]
        littable = fmap (\(MkAllOf lrow) -> (lrow LiteralKey, lrow LiteralValue)) $ tables $ MkTupleTableSel QSLiteral
    for_ (tables $ MkTupleTableSel QSProperty) $ \(MkAllOf row) -> let
        p = row TriplePredicate
        s = row TripleSubject
        v = row TripleValue
        lv =
            case lookup v littable of
                Just l -> show l
                Nothing -> show v
        in putStrLn $ show p ++ " " ++ show s ++ " = " ++ lv

qInterpretTextAtType ::
    forall t m.
    (?library :: LibraryContext, HasQType QPolyShim 'Negative t, MonadIO m, MonadThrow QLocatedError m) =>
    FilePath ->
    Text ->
    [String] ->
    [(ImplicitName, QValue)] ->
    m t
qInterpretTextAtType puipath puitext args impls = let
    arglist = qToValue @(NonEmpty Text) $ fmap pack $ puipath :| args
    in fromInterpretResult
        $ runPinaforeScoped puipath
        $ parseToValueUnify puitext
        $ (MkImplicitName "arglist", arglist)
        : impls

qInterpretScriptText ::
    (?library :: LibraryContext, MonadIO m, MonadThrow QLocatedError m) =>
    FilePath ->
    Text ->
    [String] ->
    [(ImplicitName, QValue)] ->
    m (View ())
qInterpretScriptText puipath puitext args impls = do
    action <- qInterpretTextAtType @(Action TopType) puipath puitext args impls
    return $ runAction $ fmap (\MkTopType -> ()) $ action

qInterpretScriptTextWithArgs ::
    (?library :: LibraryContext, MonadIO m, MonadThrow QLocatedError m) =>
    FilePath ->
    Text ->
    [String] ->
    [(Text, Text)] ->
    m (View ())
qInterpretScriptTextWithArgs puipath puitext args implArgs = do
    let impls = fmap (\(n, v) -> (MkImplicitName $ MkName n, qToValue v)) implArgs
    qInterpretScriptText puipath puitext args impls

qInterpretScriptFile :: (?library :: LibraryContext) => FilePath -> [String] -> [(Text, Text)] -> View (View ())
qInterpretScriptFile fpath args implArgs = do
    ptext <- liftIO $ readFile fpath
    qInterpretScriptTextWithArgs fpath (decodeUtf8 $ toStrict ptext) args implArgs

qInteractHandles :: (?library :: LibraryContext) => Handle -> Handle -> Bool -> View ()
qInteractHandles inh outh echo = interact inh outh echo

qInteract :: (?library :: LibraryContext) => View ()
qInteract = qInteractHandles stdin stdout False
