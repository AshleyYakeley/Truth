module Pinafore.Language.Type.Storable.OpenEntity
    ( OpenEntityType (..)
    , OpenEntity (..)
    , OpenEntityFamily (..)
    , openEntityFamilyWitness
    , openEntityGroundType
    , getOpenEntityType
    , getInstantiableOpenEntityType
    )
where

import Import
import Pinafore.Language.Error
import Pinafore.Language.Interpreter
import Pinafore.Language.Type.Family
import Pinafore.Language.Type.Ground
import Pinafore.Language.Type.Identified
import Pinafore.Language.Type.Storable.Type

type OpenEntityType :: Nat -> Type
data OpenEntityType tid
    = MkOpenEntityType
        FullName
        (TypeIDType tid)
        InstantiationPolicy

instance TestEquality OpenEntityType where
    testEquality (MkOpenEntityType _ t1 _) (MkOpenEntityType _ t2 _) = do
        Refl <- testEquality t1 t2
        return Refl

instance ExprShow (OpenEntityType tid) where
    exprShowPrec (MkOpenEntityType n _ ia) =
        ( case ia of
            OpenInstantiationPolicy -> ""
            AbstractInstantiationPolicy -> "abstract "
            SealedInstantiationPolicy -> "sealed "
        )
            <> exprShowPrec n

type OpenEntity :: Nat -> Type
newtype OpenEntity tid = MkOpenEntity
    { unOpenEntity :: Entity
    }
    deriving newtype (Eq, Random)

data OpenEntityFamily :: FamilyKind where
    MkOpenEntityFamily :: OpenEntityType tid -> OpenEntityFamily (OpenEntity tid)

instance TestHetEquality OpenEntityFamily where
    testHetEquality (MkOpenEntityFamily t1) (MkOpenEntityFamily t2) = do
        Refl <- testEquality t1 t2
        return HRefl

openEntityFamilyWitness :: IOWitness ('MkWitKind OpenEntityFamily)
openEntityFamilyWitness = $(iowitness [t|'MkWitKind OpenEntityFamily|])

openEntityGroundType :: forall tid. OpenEntityType tid -> QGroundType '[] (OpenEntity tid)
openEntityGroundType oet = let
    storability :: Storability '[] (OpenEntity tid)
    storability = let
        stbKind = NilListType
        stbCovaryMap = covarymap
        stbAdapterExprKnot :: QExprKnot (WithStoreAdapterArgs (OpenEntity tid) StoreAdapter)
        stbAdapterExprKnot =
            pureAppKnot $ MkAllFor $ \NilArguments -> invmap MkOpenEntity unOpenEntity plainStoreAdapter
        in MkStorability{..}
    props = singleGroundProperty storabilityProperty storability
    in singleGroundType' (MkFamilialType openEntityFamilyWitness $ MkOpenEntityFamily oet) props $ exprShowPrec oet

getOpenEntityType :: QNonpolarType a -> QInterpreter (Some OpenEntityType)
getOpenEntityType (ToGroundedNonpolarType (MkNonpolarGroundedType gt NilCCRArguments))
    | Just (MkOpenEntityFamily oet) <- getGroundFamily openEntityFamilyWitness gt = return $ MkSome oet
getOpenEntityType tm = throw $ InterpretTypeNotOpenEntityError $ exprShow tm

getInstantiableOpenEntityType :: QNonpolarType a -> QInterpreter (Some OpenEntityType)
getInstantiableOpenEntityType tm = do
    st@(MkSome (MkOpenEntityType _ _ ia)) <- getOpenEntityType tm
    case ia of
        AbstractInstantiationPolicy -> throw $ InterpretOpenEntityTypeNotInstantiableError $ exprShow tm
        _ -> return st
