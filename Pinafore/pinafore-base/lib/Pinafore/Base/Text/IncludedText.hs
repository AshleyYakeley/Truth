module Pinafore.Base.Text.IncludedText (IncludedText, includeText, runIncludedText) where

import Shapes

import Pinafore.Base.Text.PlainText
import Pinafore.Base.Text.ToText

data IncludedText a = MkIncludedText Text [(a, Text)] deriving stock (Eq, Ord)

instance Functor IncludedText where
    fmap ab (MkIncludedText t ats) = MkIncludedText t $ fmap (\(a, t1) -> (ab a, t1)) ats

instance Semigroup (IncludedText a) where
    MkIncludedText a [] <> MkIncludedText b bb = MkIncludedText (a <> b) bb
    MkIncludedText a ((ae, at) : ar) <> xb = let
        MkIncludedText c cc = MkIncludedText at ar <> xb
        in MkIncludedText a ((ae, c) : cc)

instance Monoid (IncludedText a) where
    mempty = MkIncludedText mempty mempty

instance IsString (IncludedText a) where
    fromString = plainText . pack

instance PlainText (IncludedText a) where
    plainText t = MkIncludedText t []

instance ToText a => ToText (IncludedText a) where
    toText (MkIncludedText t ats) = toText t <> toText ats

includeText :: a -> IncludedText a
includeText a = MkIncludedText "" [(a, "")]

runIncludedText :: Monoid b => (Either Text a -> b) -> IncludedText a -> b
runIncludedText f (MkIncludedText t ats) = f (Left t) <> mconcat (fmap (\(a, t1) -> f (Right a) <> f (Left t1)) ats)
