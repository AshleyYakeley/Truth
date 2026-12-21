module Changes.World.GNOME.GTK.Clipboard (getTheClipboardModel) where

import Data.ByteString (packCStringLen)
import Foreign.Ptr

import Changes.World.GNOME.GI
import Changes.World.GNOME.GTK.Main
import Import
import Import.GI qualified as GI

getFormatsMimeTypes :: GI.ContentFormats -> GSemiview 'Locked [Text]
getFormatsMimeTypes cf = do
    (mtypes, _) <- GI.contentFormatsGetMimeTypes cf
    return $ fromMaybe [] mtypes

memoryOutputStreamGetByteString :: GI.MemoryOutputStream -> GSemiview 'Locked StrictByteString
memoryOutputStreamGetByteString stream = do
    ptr <- GI.memoryOutputStreamGetData stream
    sz <- GI.memoryOutputStreamGetDataSize stream
    liftIO $ packCStringLen (castPtr ptr, fromIntegral sz)

getProviderContents :: GI.ContentProvider -> Text -> GSemiview 'Locked StrictByteString
getProviderContents provider mimeType = runSyncInNewContext $ \putFinish -> do
    stream <- GI.memoryOutputStreamNewResizable
    MkWRaised unliftIO <- askUnliftIO
    let
        callback :: GI.AsyncReadyCallback
        callback _ result = unliftIO $ putFinish $ do
            GI.contentProviderWriteMimeTypeFinish provider result
            memoryOutputStreamGetByteString stream
    GI.contentProviderWriteMimeTypeAsync provider mimeType stream 0 (Nothing @GI.Cancellable) (Just callback)

singleProvider :: Text -> StrictByteString -> GSemiview 'Locked GI.ContentProvider
singleProvider mimeType bs = do
    bytes <- GI.bytesNew $ Just bs
    GI.contentProviderNewForBytes mimeType bytes

unionProviders :: NonEmpty GI.ContentProvider -> GSemiview 'Locked GI.ContentProvider
unionProviders = \case
    provider :| [] -> return provider
    providers -> GI.contentProviderNewUnion $ Just $ toList providers

mediaToProvider :: Media -> GSemiview 'Locked GI.ContentProvider
mediaToProvider (MkMedia mediaType bs) = singleProvider (encode textMediaTypeCodec mediaType) bs

readClipboard :: GI.Clipboard -> GSemiview 'Locked [Media]
readClipboard clipboard = do
    mprovider <- GI.clipboardGetContent clipboard
    case mprovider of
        Nothing -> return []
        Just provider -> do
            formats <- GI.contentProviderRefFormats provider
            mimeTypes <- getFormatsMimeTypes formats
            forf mimeTypes $ \mimeType -> do
                for (decode textMediaTypeCodec mimeType) $ \mediaType -> do
                    bs <- getProviderContents provider mimeType
                    return $ MkMedia mediaType bs

writeClipboard :: GI.Clipboard -> [Media] -> GSemiview 'Locked Bool
writeClipboard clipboard medias = do
    mprovider <- for (nonEmpty medias) $ \nmedias -> do
        providers <- for nmedias mediaToProvider
        unionProviders providers
    GI.clipboardSetContent clipboard mprovider

getClipboardModel :: GI.Clipboard -> GView 'Unlocked (Model (WholeUpdate [Media]))
getClipboardModel clipboard = do
    MkWRaised unlift <- trustMeNoUnlockedUI @'Unlocked $ lift askUnliftIO
    let
        refReadIO :: Readable IO (WholeReader [Media])
        refReadIO ReadWhole = unlift $ gsvRunLocked $ readClipboard clipboard
        refEditIO :: NonEmpty (WholeEdit [Media]) -> IO (Maybe (EditSource -> IO ()))
        refEditIO edits =
            case last edits of
                MkWholeReaderEdit medias -> return $ Just $ \_ -> do
                    _ <- unlift $ gsvRunLocked $ writeClipboard clipboard medias
                    return ()
        refRead :: Readable (ReaderT () IO) (WholeReader [Media])
        refRead r = liftIO $ refReadIO r
        refEdit :: NonEmpty (WholeEdit [Media]) -> ReaderT () IO (Maybe (EditSource -> ReaderT () IO ()))
        refEdit edits = do
            maction <- liftIO $ refEditIO edits
            return $ fmap (\action esrc -> liftIO $ action esrc) maction
        refCommitTask :: Task IO ()
        refCommitTask = mempty
        ref :: Reference (WholeEdit [Media])
        ref = MkResource (pure ()) MkAReference{..}
    gvLiftLifecycle $ makeReflectingModel ref

getTheClipboardModel :: GView 'Unlocked (Model (WholeUpdate [Media]))
getTheClipboardModel = do
    mdisplay <- gvRunLocked GI.displayGetDefault
    case mdisplay of
        Just display -> do
            clipboard <- gvRunLocked $ GI.displayGetClipboard display
            getClipboardModel clipboard
        Nothing -> fail "No GDK display"
