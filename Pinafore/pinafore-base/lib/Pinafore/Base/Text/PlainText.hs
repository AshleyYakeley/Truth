module Pinafore.Base.Text.PlainText where

import Shapes

class Monoid t => PlainText t where
    plainText :: Text -> t

instance PlainText Text where
    plainText t = t

instance PlainText String where
    plainText = unpack
