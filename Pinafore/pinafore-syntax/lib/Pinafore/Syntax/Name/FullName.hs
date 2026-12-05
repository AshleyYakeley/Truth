module Pinafore.Syntax.Name.FullName where

import Shapes

import Pinafore.Syntax.Name.Name
import Pinafore.Syntax.Name.Namespace
import Pinafore.Syntax.Name.Show.Text

data FullName
    = MkFullName Name Namespace
    | InternalName Int
    deriving stock (Eq, Ord)

fnName :: FullName -> Maybe Name
fnName (MkFullName name _) = Just name
fnName InternalName{} = Nothing

fnSpace :: FullName -> Maybe Namespace
fnSpace (MkFullName _ ns) = Just ns
fnSpace InternalName{} = Nothing

pattern RootFullName :: Name -> FullName
pattern RootFullName n = MkFullName n RootNamespace

-- | The companion namespace of N is a namespace with the same name as N.
fnCompanion :: FullName -> Maybe Namespace
fnCompanion (MkFullName name ns) = Just $ namespaceAppend [name] ns
fnCompanion InternalName{} = Nothing

fullNameToRoot :: FullName -> Maybe Name
fullNameToRoot (RootFullName n) = Just n
fullNameToRoot _ = Nothing

instance ShowText FullName where
    showText (MkFullName name RootNamespace)
        | nameIsInfix name = showText name
    showText (MkFullName name RootNamespace) = showText name <> "."
    showText (MkFullName name nsn) = showText name <> "." <> showText nsn
    showText (InternalName serial) = "%var-" <> showText serial

instance Show FullName where
    show = unpack . showText

fullNameFromStringMaybe :: String -> Maybe FullName
fullNameFromStringMaybe s =
    fmap RootFullName (infixNameFromString s)
        <|> do
            nt <- nonEmpty $ splitSeq "." s
            case nt of
                "" :| "" : nss -> do
                    nspace <- namespaceFromStrings nss
                    return $ MkFullName "." nspace
                _ -> do
                    name <- nameFromString $ head nt
                    nspace <- namespaceFromStrings $ tail nt
                    return $ MkFullName name nspace

instance IsString FullName where
    fromString s =
        fromMaybe (error $ "bad FullName: " <> show s)
            $ fullNameFromStringMaybe s
