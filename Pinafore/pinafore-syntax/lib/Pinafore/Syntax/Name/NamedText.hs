module Pinafore.Syntax.Name.NamedText where

import Pinafore.Base
import Shapes

import Pinafore.Syntax.Name.FullName
import Pinafore.Syntax.Name.FullNameRef
import Pinafore.Syntax.Name.Namespace
import Pinafore.Syntax.Name.Show.Text

data NamedTextItem
    = FullNameNTI FullName
    | NamespaceNTI Namespace
    deriving stock (Eq, Ord)

instance ToText NamedTextItem where
    toText (FullNameNTI fn) = showText fn
    toText (NamespaceNTI ns) = showText ns

type NamedText = IncludedText NamedTextItem

runNamedText :: (NamedTextItem -> Text) -> NamedText -> Text
runNamedText ft = runIncludedText $ \case
    Left t -> t
    Right nti -> ft nti

runRelativeNamedText :: [Namespace] -> NamedText -> Text
runRelativeNamedText basenss =
    runNamedText $ \case
        FullNameNTI fn -> showText $ relativeFullName basenss fn
        NamespaceNTI ns -> showText $ relativeNamespace basenss ns

type PrecNamedText = PrecText NamedText

identifierPrecNamedText :: Text -> PrecNamedText
identifierPrecNamedText t = nameTextToPrec $ toNamedText t

precToPrecNamedText :: PrecText Text -> PrecNamedText
precToPrecNamedText = fmap plainText

-- | for text-like types only
class ToNamedText t where
    toNamedText :: t -> NamedText
    default toNamedText :: ToText t => t -> NamedText
    toNamedText x = plainText $ toText x

instance ToNamedText NamedText where
    toNamedText t = t

instance ToNamedText Text

instance ToNamedText String

instance ToNamedText t => ToNamedText (PrecText t) where
    toNamedText = toNamedText . precTextText
