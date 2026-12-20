module Pinafore.Syntax.Syntax where

import Language.Expression.Dolan
import Pinafore.Base
import Shapes
import Text.Parsec (SourcePos)

import Pinafore.Syntax.Name
import Pinafore.Syntax.ReadShow

data WithSourcePos t
    = MkWithSourcePos
        SourcePos
        t
    deriving stock Eq

getSourcePos :: WithSourcePos t -> SourcePos
getSourcePos (MkWithSourcePos spos _) = spos

instance ExprShow t => ExprShow (WithSourcePos t) where
    exprShowPrec (MkWithSourcePos _ expr) = exprShowPrec expr

data SyntaxWithDoc t
    = MkSyntaxWithDoc
        RawMarkdown
        t
    deriving stock Eq

data SyntaxDataConstructor extra
    = PlainSyntaxConstructor
        [SyntaxType]
        extra
    | RecordSyntaxConstructor [SyntaxSignature]
    deriving stock Eq

data SyntaxConstructorOrSubtype extra
    = ConstructorSyntaxConstructorOrSubtype
        FullName
        (SyntaxDataConstructor extra)
    | SubtypeSyntaxConstructorOrSubtype
        FullName
        [SyntaxWithDoc (SyntaxConstructorOrSubtype extra)]
    deriving stock Eq

type SyntaxStorableDatatypeConstructorOrSubtype = SyntaxConstructorOrSubtype Anchor

data SyntaxSignature'
    = SupertypeConstructorSyntaxSignature FullNameRef
    | ValueSyntaxSignature
        Name
        SyntaxType
        (Maybe SyntaxExpression)
    deriving stock Eq

type SyntaxSignature = SyntaxWithDoc (WithSourcePos SyntaxSignature')

data SyntaxTypeParameter
    = PositiveSyntaxTypeParameter Name
    | NegativeSyntaxTypeParameter Name
    | RangeSyntaxTypeParameter
        Name
        Name -- negative, positive
    | DoubleRangeSyntaxTypeParameter Name
    deriving stock Eq

instance ExprShow SyntaxTypeParameter where
    exprShowPrec (PositiveSyntaxTypeParameter v) = namedTextPrec 0 $ "+" <> exprShow v
    exprShowPrec (NegativeSyntaxTypeParameter v) = namedTextPrec 0 $ "-" <> exprShow v
    exprShowPrec (RangeSyntaxTypeParameter vn vp) = namedTextPrec 0 $ "(-" <> exprShow vn <> ",+" <> exprShow vp <> ")"
    exprShowPrec (DoubleRangeSyntaxTypeParameter v) = namedTextPrec 0 $ exprShow v

type SyntaxPlainDatatypeConstructorOrSubtype = SyntaxConstructorOrSubtype ()

data InstantiationPolicy = OpenInstantiationPolicy | AbstractInstantiationPolicy | SealedInstantiationPolicy deriving stock Eq

data SyntaxRecursiveTypeDeclaration
    = StorableDatatypeSyntaxRecursiveTypeDeclaration
        [SyntaxTypeParameter]
        [SyntaxWithDoc SyntaxStorableDatatypeConstructorOrSubtype]
    | PlainDatatypeSyntaxRecursiveTypeDeclaration
        [SyntaxTypeParameter]
        (Maybe SyntaxType)
        [SyntaxWithDoc SyntaxPlainDatatypeConstructorOrSubtype]
    | OpenEntitySyntaxRecursiveTypeDeclaration InstantiationPolicy
    deriving stock Eq

data SyntaxNonrecursiveTypeDeclaration
    = EquivalentSyntaxNonrecursiveTypeDeclaration
        Bool
        [SyntaxTypeParameter]
        SyntaxType
    | PredicateSyntaxNonrecursiveTypeDeclaration
        Bool
        SyntaxType
        SyntaxExpression
    deriving stock Eq

data SyntaxRecursiveDeclaration'
    = TypeSyntaxDeclaration
        FullName
        SyntaxRecursiveTypeDeclaration
    | SubtypeSyntaxDeclaration
        TrustOrVerify
        SyntaxType
        SyntaxType
        (Maybe SyntaxExpression)
    | BindingSyntaxDeclaration SyntaxBinding
    deriving stock Eq

type SyntaxRecursiveDeclaration = SyntaxWithDoc (WithSourcePos SyntaxRecursiveDeclaration')

data SyntaxNameRefItem
    = NameSyntaxNameRefItem FullNameRef
    | NamespaceSyntaxNameRefItem NamespaceRef
    deriving stock Eq

data SyntaxDeclaration'
    = DirectSyntaxDeclaration SyntaxRecursiveDeclaration'
    | NonrecursiveTypeSyntaxDeclaration
        FullName
        SyntaxNonrecursiveTypeDeclaration
    | RecordSyntaxDeclaration
        FullName
        [SyntaxSignature]
        (Maybe SyntaxType)
        SyntaxExpression
    | DeclaratorSyntaxDeclaration SyntaxDeclarator
    | DeclaratorInSyntaxDeclaration
        SyntaxDeclarator
        SyntaxDeclaration
    | ExposeDeclaration [SyntaxNameRefItem]
    | NamespaceSyntaxDeclaration
        Bool
        Namespace
        [SyntaxDeclaration]
    | DocSectionSyntaxDeclaration
        Text
        [SyntaxDeclaration]
    | SpliceSyntaxDeclaration SyntaxExpression
    | DebugSyntaxDeclaration FullNameRef
    deriving stock Eq

type SyntaxDeclaration = SyntaxWithDoc (WithSourcePos SyntaxDeclaration')

data SyntaxNamespaceWith
    = MkSyntaxNamespaceWith
        Namespace
        (Maybe (Bool, [SyntaxNameRefItem]))
        Namespace
    deriving stock Eq

data SyntaxDeclarator
    = SDLetSeq [SyntaxDeclaration]
    | SDLetRec [SyntaxRecursiveDeclaration]
    | SDImport [ModuleName]
    | SDWith [SyntaxNamespaceWith]
    deriving stock Eq

data SyntaxVariance
    = CoSyntaxVariance
    | ContraSyntaxVariance
    deriving stock Eq

instance ExprShow SyntaxVariance where
    exprShowPrec CoSyntaxVariance = "+"
    exprShowPrec ContraSyntaxVariance = "-"

newtype SyntaxGroundType
    = ConstSyntaxGroundType FullNameRef
    deriving stock Eq

data SyntaxTypeArgument
    = MkSyntaxTypeArgument [(Maybe SyntaxVariance, SyntaxType)]
    deriving stock Eq

pattern SimpleSyntaxTypeArgument ::
    SyntaxType -> SyntaxTypeArgument
pattern SimpleSyntaxTypeArgument t =
    MkSyntaxTypeArgument [(Nothing, t)]

instance ExprShow SyntaxTypeArgument where
    exprShowPrec (SimpleSyntaxTypeArgument t) = exprShowPrec t
    exprShowPrec (MkSyntaxTypeArgument args) = let
        showArg (mv, t) = exprShow mv <> exprShow t
        in namedTextPrec 0 $ "{" <> ointercalate "," (fmap showArg args) <> "}"

data SyntaxType'
    = SingleSyntaxType
        SyntaxGroundType
        [SyntaxTypeArgument]
    | VarSyntaxType Name
    | OrSyntaxType
        SyntaxType
        SyntaxType
    | AndSyntaxType
        SyntaxType
        SyntaxType
    | TopSyntaxType
    | BottomSyntaxType
    | RecursiveSyntaxType
        Name
        SyntaxType
    deriving stock Eq

typeOperatorFixity :: Name -> Fixity
typeOperatorFixity "->" = MkFixity AssocRight 5
typeOperatorFixity "+:" = MkFixity AssocRight 3
typeOperatorFixity "*:" = MkFixity AssocRight 2
typeOperatorFixity "*?" = MkFixity AssocRight 2
typeOperatorFixity "|" = MkFixity AssocRight 1
typeOperatorFixity "&" = MkFixity AssocRight 1
typeOperatorFixity _ = MkFixity AssocLeft 2

applyTypeOperatorPrecNamedText :: PrecNamedText -> Name -> PrecNamedText -> PrecNamedText
applyTypeOperatorPrecNamedText ta n tb = applyOpPrecNamedText ta (toText $ exprShow n, typeOperatorFixity n) tb

instance ExprShow SyntaxType' where
    exprShowPrec (VarSyntaxType v) = exprShowPrec v
    exprShowPrec (OrSyntaxType ta tb) = applyTypeOperatorPrecNamedText (exprShowPrec ta) "|" (exprShowPrec tb)
    exprShowPrec (AndSyntaxType ta tb) = applyTypeOperatorPrecNamedText (exprShowPrec ta) "&" (exprShowPrec tb)
    exprShowPrec TopSyntaxType = "None"
    exprShowPrec BottomSyntaxType = "Any"
    exprShowPrec (RecursiveSyntaxType n pt) = namedTextPrec 7 $ "rec " <> exprShow n <> ". " <> exprPrecShow 7 pt
    exprShowPrec (SingleSyntaxType (ConstSyntaxGroundType (MkFullNameRef n _)) [ta, tb])
        | nameIsInfix n = applyTypeOperatorPrecNamedText (exprShowPrec ta) n (exprShowPrec tb)
    exprShowPrec (SingleSyntaxType (ConstSyntaxGroundType n) []) = namedTextPrec 0 $ exprShow n
    exprShowPrec (SingleSyntaxType (ConstSyntaxGroundType n) args) =
        namedTextPrec 1 $ exprShow n <> concatmap (\arg -> " " <> exprPrecShow 0 arg) args

type SyntaxType = WithSourcePos SyntaxType'

data SyntaxBinding
    = MkSyntaxBinding
        SyntaxPattern
        SyntaxExpression
    deriving stock Eq

data SyntaxRecordArgList = MkSyntaxRecordArgList Bool [(Name, SyntaxExpression)]
    deriving stock Eq

data SyntaxConstructor
    = SLNumber Number
    | SLString Text
    | SLNamedConstructor
        FullNameRef
        (Maybe SyntaxRecordArgList)
    | SLPair
    | SLUnit
    deriving stock Eq

instance ExprShow SyntaxRecordArgList where
    exprShowPrec (MkSyntaxRecordArgList wild vv) =
        namedTextPrec 7
            $ intercalate ";" (["*" | wild] <> fmap (\(n, _) -> exprPrecShow 6 n <> "=<expr>") vv)

instance ExprShow SyntaxConstructor where
    exprShowPrec (SLNumber x) = precToPrecNamedText $ showPinafore x
    exprShowPrec (SLString x) = precToPrecNamedText $ showPinafore x
    exprShowPrec (SLNamedConstructor x mv) =
        namedTextPrec 7 (exprPrecShow 6 x)
            <> case mv of
                Nothing -> ""
                Just rb -> " of " <> exprShowPrec rb <> " end"
    exprShowPrec SLPair = "(,)"
    exprShowPrec SLUnit = "()"

data SyntaxPattern'
    = AnySyntaxPattern
    | VarSyntaxPattern Namespace FullNameRef
    | BothSyntaxPattern
        SyntaxPattern
        SyntaxPattern
    | ConstructorSyntaxPattern
        Namespace
        SyntaxConstructor
        [SyntaxPattern]
    | RecordSyntaxPattern Namespace FullNameRef Bool [SyntaxBinding]
    | TypedSyntaxPattern
        SyntaxPattern
        SyntaxType
    | DynamicTypedSyntaxPattern
        SyntaxPattern
        SyntaxType
    | NamespaceSyntaxPattern
        SyntaxPattern
        NamespaceRef
    | LetSyntaxPattern
        SyntaxPattern
        [SyntaxBinding]
    | DebugSyntaxPattern
        Text
        SyntaxPattern
    deriving stock Eq

instance ExprShow SyntaxPattern' where
    exprShowPrec AnySyntaxPattern = "_"
    exprShowPrec (VarSyntaxPattern _ v) = exprShowPrec v
    exprShowPrec (BothSyntaxPattern a b) = namedTextPrec 6 $ exprPrecShow 5 a <> "@" <> exprPrecShow 5 b
    exprShowPrec (ConstructorSyntaxPattern ns c pp) =
        namedTextPrec 7 $ exprPrecShow 6 ns <> " " <> exprPrecShow 6 c <> concatmap (\p -> " " <> exprPrecShow 6 p) pp
    exprShowPrec (RecordSyntaxPattern _ c wild bb) = namedTextPrec 7 $ exprShow c <> " {" <> intercalate "; " (fmap (\(MkSyntaxBinding bp _) -> exprShow bp <> " = <expr>") bb <> ["*" | wild]) <> "}"
    exprShowPrec (TypedSyntaxPattern p t) = namedTextPrec 7 $ exprPrecShow 6 p <> ": " <> exprPrecShow 6 t
    exprShowPrec (DynamicTypedSyntaxPattern p t) = namedTextPrec 7 $ exprPrecShow 6 p <> ":? " <> exprPrecShow 6 t
    exprShowPrec (NamespaceSyntaxPattern p n) = namedTextPrec 7 $ exprPrecShow 6 p <> " as " <> exprPrecShow 6 n
    exprShowPrec (LetSyntaxPattern p bb) =
        namedTextPrec 8
            $ exprPrecShow 8 p
            <> " let {"
            <> intercalate "; " (fmap (\(MkSyntaxBinding bp _) -> exprShow bp <> " = <expr>") bb)
            <> "}"
    exprShowPrec (DebugSyntaxPattern t p) = namedTextPrec 7 $ "debug " <> fromString (show t) <> " " <> exprPrecShow 6 p

type SyntaxPattern = WithSourcePos SyntaxPattern'

data SyntaxCase
    = MkSyntaxCase
        SyntaxPattern
        SyntaxExpression
    deriving stock Eq

data SyntaxMulticase (n :: PeanoNat)
    = MkSyntaxMulticase
        (FixedList n SyntaxPattern)
        SyntaxExpression

syntaxMulticaseLength :: SyntaxMulticase n -> PeanoNatType n
syntaxMulticaseLength (MkSyntaxMulticase l _) = fixedListLength l

instance TestEquality SyntaxMulticase where
    testEquality (MkSyntaxMulticase patsa expa) (MkSyntaxMulticase patsb expb) = do
        Refl <- testEquality (fixedListLength patsa) (fixedListLength patsb)
        if expa == expb
            then Just Refl
            else Nothing

instance Eq (SyntaxMulticase n) where
    a == b = isJust $ testEquality a b

data SyntaxConstant
    = SCIfThenElse
    | SCConstructor SyntaxConstructor
    deriving stock Eq

data SyntaxMulticaseList
    = forall (n :: PeanoNat). MkSyntaxMulticaseList
        (PeanoNatType n)
        [SyntaxMulticase n]

instance Eq SyntaxMulticaseList where
    MkSyntaxMulticaseList na aa == MkSyntaxMulticaseList nb bb =
        fromMaybe False $ do
            Refl <- testEquality na nb
            return $ aa == bb

data SyntaxExpression'
    = SESubsume
        SyntaxExpression
        SyntaxType
    | SEConst SyntaxConstant
    | SEVar
        Namespace
        FullNameRef
        (Maybe SyntaxRecordArgList)
    | SEImplicitVar ImplicitName
    | SEApply
        SyntaxExpression
        SyntaxExpression
    | SEAbstract SyntaxCase
    | SEAbstracts (Some SyntaxMulticase)
    | SEMatch [SyntaxCase]
    | SEMatches SyntaxMulticaseList
    | SEAppQuote SyntaxExpression
    | SEAppUnquote SyntaxExpression
    | SEImply
        [(ImplicitName, Maybe SyntaxType, SyntaxExpression)]
        SyntaxExpression
    | SEDecl
        SyntaxDeclarator
        SyntaxExpression
    | SEList [SyntaxExpression]
    | -- macro stuff
      SESplice SyntaxExpression
    | SEQuoteExpression SyntaxExpression
    | SEQuoteScope [SyntaxDeclaration]
    | SEQuoteType SyntaxType
    | SEQuoteAnchor Anchor
    | -- debug
      SEDebug
        Text
        SyntaxExpression
    deriving stock Eq

seConst :: SourcePos -> SyntaxConstant -> SyntaxExpression
seConst spos sc = MkWithSourcePos spos $ SEConst sc

seAbstract :: SourcePos -> SyntaxPattern -> SyntaxExpression -> SyntaxExpression
seAbstract spos pat expr = MkWithSourcePos spos $ SEAbstract $ MkSyntaxCase pat expr

seApply :: SourcePos -> SyntaxExpression -> SyntaxExpression -> SyntaxExpression
seApply spos f a = MkWithSourcePos spos $ SEApply f a

seApplys :: SourcePos -> SyntaxExpression -> [SyntaxExpression] -> SyntaxExpression
seApplys _ f [] = f
seApplys spos f (a : aa) = seApplys spos (seApply spos f a) aa

type SyntaxExpression = WithSourcePos SyntaxExpression'

data SyntaxModule
    = MkSyntaxModule [SyntaxDeclaration]
