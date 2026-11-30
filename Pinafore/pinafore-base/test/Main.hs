module Main
    ( main
    )
where

import Changes.Core
import Shapes
import Shapes.Test

import Pinafore.Base
import Test.Anchor
import Test.Numeric

tests :: TestTree
tests = testTree "pinafore-base" [testNumeric, testAnchor, testOverlay, testInverseFiniteSet]

testOverlay :: TestTree
testOverlay = testTree "storage overlay" $ do
    p <- MkPredicate <$> randomIO
    s <- newEntity
    t <- newEntity
    a <- newEntity
    b <- newEntity
    let
        storage :: [(Entity, Entity)] -> Readable IO QStorageRead
        storage rows = \case
            QStorageReadGet adapter _ subject -> return $ maybeToKnow $ lookup (storeAdapterConvert adapter subject) rows
            QStorageReadLookup _ value -> return $ setFromList [subject | (subject, v) <- rows, v == value]
            QStorageReadEntity _ _ -> return Unknown
        paired :: [(Entity, Entity)] -> [(Entity, Entity)] -> Readable IO (PairUpdateReader QStorageUpdate QStorageUpdate)
        paired upper _lower (MkTupleUpdateReader SelectFirst rt) = storage upper rt
        paired _upper lower (MkTupleUpdateReader SelectSecond rt) = storage lower rt
        rd :: Readable IO (PairUpdateReader QStorageUpdate QStorageUpdate)
        rd = paired [(s, a)] [(s, b), (t, b)]
        qsrGet subject = QStorageReadGet plainStoreAdapter p subject
        checkUpdate :: String -> [(Entity, Know Entity)] -> PairUpdate QStorageUpdate QStorageUpdate -> Readable IO (PairUpdateReader QStorageUpdate QStorageUpdate) -> IO ()
        checkUpdate label expected update rr = do
            updates <- clUpdate overlayStorageLens update rr
            assertEqual label expected $ fmap (\(MkQStorageUpdate _ subject value) -> (subject, value)) updates
    clRead overlayStorageLens rd (qsrGet s) >>= assertEqual "first store wins" (Known a)
    clRead overlayStorageLens rd (qsrGet t) >>= assertEqual "fallback read" (Known b)
    matches <- clRead overlayStorageLens rd $ QStorageReadLookup p b
    assertEqual "shadowed inverse lookup" [t] $ setToList matches
    foundDuplicates <- clRead overlayStorageLens (paired [(s, b)] [(s, b)]) $ QStorageReadLookup p b
    assertEqual "deduplicated inverse lookup" [s] $ setToList foundDuplicates
    checkUpdate "hidden lower update" [] (MkTupleUpdate SelectSecond $ MkQStorageUpdate p s $ Known b) rd
    checkUpdate "visible lower update" [(t, Known b)] (MkTupleUpdate SelectSecond $ MkQStorageUpdate p t $ Known b) rd
    checkUpdate "deletion reveals fallback" [(s, Known b)] (MkTupleUpdate SelectFirst $ MkQStorageUpdate p s Unknown) $ paired [] [(s, b)]
    checkUpdate "deletion without fallback" [(s, Unknown)] (MkTupleUpdate SelectFirst $ MkQStorageUpdate p s Unknown) $ paired [] []
    edits <- clPutEdits overlayStorageLens [MkQStorageEdit plainStoreAdapter plainStoreAdapter p s $ Known a] rd
    case edits of
        Just [MkTupleUpdateEdit SelectFirst edit] ->
            applyEdit edit (storage []) (qsrGet s) >>= assertEqual "write to first store" (Known a)
        _ -> fail "overlay edits must target only the first store"

-- Check entity-keyed reads, writes, and incremental inverse-property updates.
testInverseFiniteSet :: TestTree
testInverseFiniteSet = testTree "inverse finite sets" $ withEntityFiniteSetKey charKey $ do
    let
        property :: StorageLensProperty Char Char Char Char (NoUpdate ())
        property = identityStorageLensProperty
        singleLens = storageLensPropertyInverseChangeLens charKey property
        singleSource :: Know Char -> Readable IO (ContextUpdateReader (NoUpdate ()) (BiWholeUpdate (Know Char) (Know Char)))
        singleSource value = subjectToReadable $ MkWithContext () value
        setLens = storageLensPropertyInverseChangeLensSet charKey charKey property
        setSource :: String -> Readable IO (ContextUpdateReader (NoUpdate ()) (EntityFiniteSetUpdate Char))
        setSource values = subjectToReadable $ MkWithContext () $ entityFiniteSetFromList charKey values
        keysOf :: Readable IO (EntityFiniteSetReader Char) -> IO String
        keysOf mr = fmap sort $ entityFiniteSetReadItems mr
    keysOf (clRead singleLens $ singleSource $ Known 'a') >>= assertEqual "single preimage" "a"
    keysOf (clRead singleLens $ singleSource Unknown) >>= assertEqual "unknown preimage" ""
    for_ [Known 'b', Unknown] $ \value -> do
        updates <- clUpdate singleLens (MkTupleUpdate SelectContent $ MkBiWholeUpdate value) $ singleSource value
        let
            result :: Readable IO (EntityFiniteSetReader Char)
            result = applyEdits (fmap entityUpdateEdit updates) $ clRead singleLens $ singleSource $ Known 'a'
        expected <- keysOf $ clRead singleLens $ singleSource value
        keysOf result >>= assertEqual "single replacement" expected
    clRead setLens (setSource "a") (KeyReadItem (charKey 'a') ReadWhole) >>= assertEqual "present" (Just 'a')
    clRead setLens (setSource "a") (KeyReadItem (charKey 'b') ReadWhole) >>= assertEqual "absent" Nothing
    for_ [(KeySetUpdateAdd 'b', "ab"), (KeySetUpdateRemove 'a', ""), (KeySetUpdateClear, "")] $ \(update, values) -> do
        updates <- clUpdate setLens (MkTupleUpdate SelectContent update) $ setSource values
        let
            result :: Readable IO (EntityFiniteSetReader Char)
            result = applyEdits (fmap entityUpdateEdit updates) $ clRead setLens $ setSource "a"
        keysOf result >>= assertEqual "set update" values
    let
        incrementalProperty :: StorageLensProperty Char Char Char Char (WholeUpdate (Bool, Char))
        incrementalProperty =
            (identityStorageLensProperty :: StorageLensProperty Char Char Char Char (WholeUpdate (Bool, Char)))
                { slpInvBaseUpdate = \(MkWholeUpdate change) -> return $ Just $ \_ -> return [change]
                }
        incrementalLens = storageLensPropertyInverseChangeLens charKey incrementalProperty
        incrementalSource :: Readable IO (ContextUpdateReader (WholeUpdate (Bool, Char)) (BiWholeUpdate (Know Char) (Know Char)))
        incrementalSource (MkTupleUpdateReader SelectContent ReadWhole) = return $ Known 'b'
        incrementalSource (MkTupleUpdateReader SelectContext _) = fail "incremental update must not reread the set"
    added <- clUpdate incrementalLens (MkTupleUpdate SelectContext $ MkWholeUpdate (True, 'b')) incrementalSource
    case added of
        [KeySetUpdateAdd 'b'] -> return ()
        _ -> fail "insertion must emit one addition without clearing the set"
    removed <- clUpdate incrementalLens (MkTupleUpdate SelectContext $ MkWholeUpdate (False, 'b')) incrementalSource
    case removed of
        [KeySetUpdateRemove 'b'] -> return ()
        _ -> fail "removal must carry the removed item"
    edits <- clPutEdits setLens [KeyEditInsertReplace 'b'] $ setSource "a"
    case edits of
        Just [MkTupleUpdateEdit SelectContent (KeyEditInsertReplace 'b')] -> return ()
        _ -> fail "inverse insertion must insert the item"

charKey :: Char -> Entity
charKey c = hashToEntity $ \s -> [s (pack [c] :: Text)]

entityUpdateEdit :: EntityFiniteSetUpdate Char -> EntityFiniteSetEdit Char
entityUpdateEdit (KeySetUpdateAdd c) = KeyEditInsertReplace c
entityUpdateEdit (KeySetUpdateRemove c) = KeyEditDelete $ charKey c
entityUpdateEdit KeySetUpdateClear = KeyEditClear

main :: IO ()
main = testMain tests
