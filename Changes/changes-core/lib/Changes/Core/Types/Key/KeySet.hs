module Changes.Core.Types.Key.KeySet where

import Changes.Core.Edit
import Changes.Core.Import
import Changes.Core.Types.Key.Key
import Changes.Core.Types.Unit
import Changes.Core.Types.Whole

data KeySetUpdate cont where
    KeySetUpdateAdd :: Item cont -> KeySetUpdate cont
    KeySetUpdateRemove :: Item cont -> KeySetUpdate cont
    KeySetUpdateClear :: KeySetUpdate cont

type instance UpdateEdit (KeySetUpdate cont) = KeyEdit cont (ConstWholeEdit (Item cont))

instance KeyContainer cont => IsUpdate (KeySetUpdate cont) where
    editUpdates (KeyEditItem _ edit) _ = never edit
    editUpdates (KeyEditDelete key) mr = do
        old <- mr $ KeyReadItem key ReadWhole
        return $ fmap KeySetUpdateRemove $ toList old
    editUpdates (KeyEditInsertReplace item) mr = do
        old <- mr $ KeyReadItem (itemKey @cont item) ReadWhole
        return $ (fmap KeySetUpdateRemove $ toList old) ++ [KeySetUpdateAdd item]
    editUpdates KeyEditClear _ = return [KeySetUpdateClear]

instance FullUpdate (KeySetUpdate cont) where
    replaceUpdate mr write = do
        write KeySetUpdateClear
        allkeys <- mr KeyReadKeys
        for_ allkeys $ \key -> do
            item <- mr $ KeyReadItem key ReadWhole
            for_ item $ write . KeySetUpdateAdd
