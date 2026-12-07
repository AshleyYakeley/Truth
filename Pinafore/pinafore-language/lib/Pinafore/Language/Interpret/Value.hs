module Pinafore.Language.Interpret.Value
    ( interpretValue
    )
where

import Import
import Pinafore.Language.Error
import Pinafore.Language.Expression
import Pinafore.Language.Interpreter
import Pinafore.Language.Type
import Pinafore.Language.VarID

interpretRecordValue :: QRecordValue -> Maybe (Bool, [(Name, QExpression)]) -> QInterpreter QExpression
interpretRecordValue (MkQRecordValue items rvexpr@(MkSealedFExpression vtype _)) marglist = do
    let
        getsigname :: forall a. QSignature 'Positive a -> Maybe Name
        getsigname (ValueSignature _ name _ _) = Just name
        signames :: [Name]
        signames = catMaybes $ listTypeToList getsigname items
        (wild, args) = fromMaybe (False, []) marglist
        argmap :: Map Name QExpression
        argmap = mapFromList args
    for_ args $ \(name, _) -> unless (elem name signames) $ throw $ RecordConstructorExtraName name
    let
        freeFixedVars = freeTypeVariables vtype
        freeFixedNames = fmap someTypeVarTName $ toList freeFixedVars
        getName mdefault name = case lookup name argmap <|> mdefault of
            Just expr -> pure expr
            Nothing | wild -> interpretValue (UnqualifiedFullNameRef name) Nothing
            Nothing -> throw $ RecordConstructorMissingName name
    sexprs <- listTypeFor items $ \case
        ValueSignature _ iname itype mdefault -> do
            iexpr <- getName (fmap (MkSealedExpression (mkShimWit itype)) mdefault) iname
            pure $ Compose $ do
                itype' <- unEndoM (renameType @QTypeSystem freeFixedNames RigidName) itype
                iexpr' <- renameMappable @QTypeSystem [] FreeName iexpr
                subsumerExpressionTo @QTypeSystem itype' iexpr'
    qRunTypeM $ runRenamer @QTypeSystem [] freeFixedNames $ do
        sexpr <- listTypeFor sexprs getCompose
        (resultExpr, ssubs) <- solveSubsumerExpression @QTypeSystem $ listProductSequence sexpr
        unEndoM (subsumerSubstitute @QTypeSystem ssubs) $ applySealedFExpression rvexpr resultExpr

interpretValue :: FullNameRef -> Maybe (Bool, [(Name, QExpression)]) -> QInterpreter QExpression
interpretValue name args = do
    mbv <- lookupMaybeValue name
    case (mbv, args) of
        (Just (ValueBoundValue e), Nothing) -> return e
        (Nothing, Nothing) -> do
            spos <- paramAsk sourcePosParam
            return $ qVar $ mkBadVarID spos name
        (Nothing, Just _) -> throw $ LookupNotDefinedError name
        (Just (ValueBoundValue _), Just _) -> throw $ LookupNotRecordConstructorError name
        (Just (RecordBoundValue rv), _) -> interpretRecordValue rv args
