module Pinafore.Syntax.Name.NamespaceConcat where

import Shapes

import Pinafore.Syntax.Name.FullNameRef
import Pinafore.Syntax.Name.NamespaceRef

class NamespaceConcat t where
    namespaceConcat :: NamespaceRef -> t -> t

instance NamespaceConcat NamespaceRef where
    namespaceConcat (AbsoluteNamespaceRef ns1) ns2 = AbsoluteNamespaceRef $ namespaceConcatRef ns1 ns2
    namespaceConcat _ (AbsoluteNamespaceRef ns) = AbsoluteNamespaceRef ns
    namespaceConcat (RelativeNamespaceRef ns1) (RelativeNamespaceRef ns2) = RelativeNamespaceRef $ ns2 <> ns1

instance NamespaceConcat FullNameRef where
    namespaceConcat ns (MkFullNameRef nn nns) = MkFullNameRef nn (namespaceConcat ns nns)
    namespaceConcat _ ref@InternalNameRef{} = ref

instance {-# OVERLAPPABLE #-} (Functor f, NamespaceConcat t) => NamespaceConcat (f t) where
    namespaceConcat nsn = fmap $ namespaceConcat nsn
