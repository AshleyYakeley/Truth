module Pinafore.Base.Text.PrecText
    ( PrecText
    , textPrec
    , nameTextToPrec
    , precText
    , precTextText
    , applyPrecText
    , FixAssoc (..)
    , Fixity (..)
    , applyOpPrecText
    )
where

import Shapes

import Pinafore.Base.Text.PlainText
import Pinafore.Base.Text.ToText

data PrecText t
    = MkPrecText Word t

instance Functor PrecText where
    fmap ab (MkPrecText p a) = MkPrecText p $ ab a

instance Semigroup t => Semigroup (PrecText t) where
    MkPrecText pa ta <> MkPrecText pb tb = MkPrecText (max pa pb) (ta <> tb)

instance Monoid t => Monoid (PrecText t) where
    mempty = MkPrecText 0 mempty

textPrec :: Word -> t -> PrecText t
textPrec = MkPrecText

nameTextToPrec :: t -> PrecText t
nameTextToPrec = textPrec 0

instance IsString t => IsString (PrecText t) where
    fromString s = nameTextToPrec $ fromString s

precText :: PlainText t => Word -> PrecText t -> t
precText c (MkPrecText p t) =
    if c < p
        then plainText "(" <> t <> plainText ")"
        else t

precTextText :: PrecText t -> t
precTextText (MkPrecText _ t) = t

instance ToText t => ToText (PrecText t) where
    toText pt = toText $ precTextText pt

applyPrecText :: PlainText t => PrecText t -> PrecText t -> PrecText t
applyPrecText f x = textPrec 1 $ precText 1 f <> plainText " " <> precText 0 x

data FixAssoc
    = AssocNone
    | AssocLeft
    | AssocRight
    deriving stock Eq

data Fixity = MkFixity
    { fixityAssoc :: FixAssoc
    , fixityPrec :: Word
    }
    deriving stock Eq

applyOpPrecText :: PlainText t => PrecText t -> (Text, Fixity) -> PrecText t -> PrecText t
applyOpPrecText a (op, MkFixity assc prec) b = let
    (leftPrec, rightPrec) = case assc of
        AssocNone -> (prec, prec)
        AssocLeft -> (succ prec, prec)
        AssocRight -> (prec, succ prec)
    in textPrec (succ prec) $ precText leftPrec a <> plainText (" " <> op <> " ") <> precText rightPrec b
