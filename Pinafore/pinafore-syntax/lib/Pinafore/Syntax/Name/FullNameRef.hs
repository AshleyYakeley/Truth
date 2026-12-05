module Pinafore.Syntax.Name.FullNameRef where

import Shapes

import Pinafore.Syntax.Name.FullName
import Pinafore.Syntax.Name.Name
import Pinafore.Syntax.Name.Namespace
import Pinafore.Syntax.Name.NamespaceRef
import Pinafore.Syntax.Name.Show.Text

data FullNameRef
    = MkFullNameRef Name NamespaceRef
    | InternalNameRef Int
    deriving stock (Eq, Ord)

fnrName :: FullNameRef -> Maybe Name
fnrName (MkFullNameRef name _) = Just name
fnrName InternalNameRef{} = Nothing

fnrSpace :: FullNameRef -> Maybe NamespaceRef
fnrSpace (MkFullNameRef _ ns) = Just ns
fnrSpace InternalNameRef{} = Nothing

pattern UnqualifiedFullNameRef :: Name -> FullNameRef
pattern UnqualifiedFullNameRef n =
    MkFullNameRef n CurrentNamespaceRef

fullNameRefToUnqualified :: FullNameRef -> Maybe Name
fullNameRefToUnqualified (UnqualifiedFullNameRef n) = Just n
fullNameRefToUnqualified _ = Nothing

instance ShowText FullNameRef where
    showText (MkFullNameRef name RootNamespaceRef)
        | nameIsInfix name = showText name
    showText (MkFullNameRef name CurrentNamespaceRef) = showText name
    showText (MkFullNameRef name RootNamespaceRef) = showText name <> "."
    showText (MkFullNameRef name ns) = showText name <> "." <> showText ns
    showText (InternalNameRef serial) = showText $ InternalName serial

instance Show FullNameRef where
    show = unpack . showText

instance IsString FullNameRef where
    fromString "." = MkFullNameRef "." CurrentNamespaceRef
    fromString s =
        case nonEmpty s of
            Just ns
                | '.' <- last ns -> fullNameRef $ fromString s
            _ -> fullNameRootRelative $ fromString s

namespaceConcatFullName :: Namespace -> FullNameRef -> FullName
namespaceConcatFullName ns (MkFullNameRef name nref) = MkFullName name (namespaceConcatRef ns nref)
namespaceConcatFullName _ (InternalNameRef serial) = InternalName serial

fullNameRef :: FullName -> FullNameRef
fullNameRef (MkFullName name ns) = MkFullNameRef name (AbsoluteNamespaceRef ns)
fullNameRef (InternalName serial) = InternalNameRef serial

fullNameRootRelative :: FullName -> FullNameRef
fullNameRootRelative (MkFullName n ns) = MkFullNameRef n (namespaceRootRelative ns)
fullNameRootRelative (InternalName serial) = InternalNameRef serial

-- | All the ways a 'FullName' can be split into a 'Namespace' and 'FullNameRef', starting with the longest 'Namespace' and shortest 'FullNameRef'.
fullNameSplits :: FullName -> [(Namespace, FullNameRef)]
fullNameSplits (MkFullName name ns) = fmap (fmap $ \nsr -> MkFullNameRef name nsr) $ namespaceSplits ns
fullNameSplits InternalName{} = []

namespaceWithinFullNameRef :: Namespace -> FullName -> Maybe FullNameRef
namespaceWithinFullNameRef na (MkFullName n nb) = fmap (MkFullNameRef n) $ namespaceWithinRef na nb
namespaceWithinFullNameRef _ InternalName{} = Nothing

namespaceRelativeFullName :: Namespace -> FullName -> FullNameRef
namespaceRelativeFullName na (MkFullName n nb) = MkFullNameRef n $ namespaceRelative na nb
namespaceRelativeFullName _ (InternalName serial) = InternalNameRef serial

relativeNamespace :: [Namespace] -> Namespace -> NamespaceRef
relativeNamespace basens fn =
    fromMaybe (namespaceRootRelative fn)
        $ choice
        $ fmap (\(ns, fref) -> ifpure (elem ns basens) fref)
        $ namespaceSplits fn

relativeFullName :: [Namespace] -> FullName -> FullNameRef
relativeFullName basens fn =
    fromMaybe (fullNameRootRelative fn)
        $ choice
        $ fmap (\(ns, fref) -> ifpure (elem ns basens) fref)
        $ fullNameSplits fn

possibleFullNames :: Namespace -> FullNameRef -> [FullName]
possibleFullNames curns = \case
    MkFullNameRef name nsn -> fmap (\ns -> MkFullName name ns) $ namespaceConcatRefM (toList $ namespaceAncestry curns) nsn
    InternalNameRef serial -> [InternalName serial]
