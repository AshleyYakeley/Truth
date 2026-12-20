module Pinafore.Language.Interpret.Expression
    ( interpretExpression
    , interpretModule
    , interpretDeclarationWith
    , interpretType
    , interpretNonpolarType
    , interpretImportDeclaration
    , interpretPattern
    )
where

import Data.Graph hiding (Forest, Tree)

import Import
import Pinafore.Language.Convert
import Pinafore.Language.Debug
import Pinafore.Language.Error
import Pinafore.Language.Expression
import Pinafore.Language.If
import Pinafore.Language.Interpret.AppNotation
import Pinafore.Language.Interpret.FreeVars
import Pinafore.Language.Interpret.Type
import Pinafore.Language.Interpret.TypeDecl
import Pinafore.Language.Interpret.Value
import Pinafore.Language.Interpreter
import Pinafore.Language.Library.Types
import Pinafore.Language.Type
import Pinafore.Language.VarID

interpretPatternConstructor :: SyntaxConstructor -> QInterpreter (Either QPatternConstructor QRecordConstructor)
interpretPatternConstructor (SLNamedConstructor name _) = lookupPatternConstructor name
interpretPatternConstructor (SLNumber v) =
    return
        $ Left
        $ qToPatternConstructor
        $ ImpureFunction
        $ pure
        $ \v' ->
            if v == v'
                then Just ()
                else Nothing
interpretPatternConstructor (SLString v) =
    return
        $ Left
        $ qToPatternConstructor
        $ ImpureFunction
        $ pure
        $ \v' ->
            if v == v'
                then Just ()
                else Nothing
interpretPatternConstructor SLUnit = return $ Left $ qToPatternConstructor $ PureFunction $ pure $ \() -> ()
interpretPatternConstructor SLPair =
    return $ Left $ qToPatternConstructor $ PureFunction $ pure $ \(a :: A, b :: B) -> (a, (b, ()))

data PatternBinding = MkPatternBinding VarID Namespace FullNameRef

type InterpretedPattern = (QPattern, [PatternBinding])

recordNameWitnesses ::
    Namespace ->
    ListType (QSignature 'Positive) tt ->
    QScopeBuilder [(SomeFor ((->) (ListVProduct tt)) (NameWitness VarID (QShimWit 'Positive)), PatternBinding)]
recordNameWitnesses ns lt =
    listTypeForList (pairListType lt $ listVProductGetters lt) $ \case
        MkPairType (ValueSignature _ name t _) f -> do
            (_, vid) <- allocateLambdaVar $ Just $ MkFullName name ns
            return (MkSomeFor (MkNameWitness vid $ mkShimWit t) f, MkPatternBinding vid ns $ UnqualifiedFullNameRef name)

constructRecordPattern :: Bool -> Namespace -> QRecordConstructor -> QScopeBuilder InterpretedPattern
constructRecordPattern bindMembers ns (MkQRecordConstructor sigs _ tt codec) = do
    (wits, bindings) <-
        if bindMembers
            then fmap unzip $ recordNameWitnesses ns $ listVTypeToType sigs
            else pure ([], [])
    let pat = MkPattern wits $ ImpureFunction $ pure $ fmap $ \a -> (a, ())
    return (MkSealedPattern (shimWitToDolan tt) $ pat . arr (decode codec), bindings)

dynamicConstructorPattern :: QPattern -> QScopeBuilder QPattern
dynamicConstructorPattern pat@(MkSealedPattern tw patw) = do
    mstw <- builderLift $ getOptGreatestDynamicSupertypeSW tw
    let
        pat' = case mstw of
            Nothing -> pat
            Just (MkShimWit stw (MkPolarShim (MkPolyComposeShim convexpr))) ->
                MkSealedPattern (mkShimWit stw) $ patw . impureFuncPattern (fmap shimToFunction convexpr)
    return pat'

interpretPattern' :: SyntaxPattern' -> QScopeBuilder InterpretedPattern
interpretPattern' AnySyntaxPattern = return (qAnyPattern, [])
interpretPattern' (VarSyntaxPattern ns n) = do
    (_, vid) <- allocateLambdaVar $ Just $ namespaceConcatFullName ns n
    return (qVarPattern vid, [MkPatternBinding vid ns n])
interpretPattern' (BothSyntaxPattern spat1 spat2) = do
    (pat1, bindings1) <- interpretPatternBindings spat1
    (pat2, bindings2) <- interpretPatternBindings spat2
    pat <- builderLift $ qBothPattern pat1 pat2
    return (pat, bindings1 <> bindings2)
interpretPattern' (ConstructorSyntaxPattern ns scons spats) = do
    pc <- builderLift $ interpretPatternConstructor scons
    (pats, argBindings) <- fmap unzip $ for spats interpretPatternBindings
    pat <- case (pc, pats) of
        (Left positional, _) -> builderLift $ qConstructPattern positional pats
        (Right rc, []) -> fmap fst $ constructRecordPattern False ns rc
        (Right _, _ : _) -> throw PatternTooManyConsArgsError
    pat' <- dynamicConstructorPattern pat
    return (pat', mconcat argBindings)
interpretPattern' (RecordSyntaxPattern ns ref wild entries) = do
    rc <- builderLift $ lookupRecordConstructor ref
    outerScope <- refGet scopeRef
    (base, members) <- constructRecordPattern True ns rc
    exprs <- for entries $ \(MkSyntaxBinding _ e) -> builderLift $ interpretExpression e
    refPut scopeRef outerScope
    (pat, bindings) <- foldM add (base, []) $ zip entries exprs
    let bound = fmap (\(MkPatternBinding _ dest n) -> namespaceConcatFullName dest n) bindings
    rest <- fmap catMaybes $ for members $ \m@(MkPatternBinding vid dest n) -> do
        let name = namespaceConcatFullName dest n
        if wild && notElem name bound then registerVariable name vid >> pure (Just m) else pure Nothing
    let
        outputs = bindings <> rest
    case pat of
        MkSealedPattern tw (MkPattern witnesses match) -> do
            let visible (MkSomeFor (MkNameWitness vid _) _) = any (\(MkPatternBinding nameID _ _) -> nameID == vid) outputs
            -- withMatch publishes every witness. Member witnesses used only by an RHS are private.
            pat' <- dynamicConstructorPattern $ MkSealedPattern tw $ MkPattern (filter visible witnesses) match
            pure (pat', outputs)
    where
        add (pat, names) (MkSyntaxBinding bp _, expr) = do
            (next, more) <- interpretPatternBindings bp
            combined <- builderLift $ qExpressionPatternMatch expr next >>= qPatternThenMatch pat
            pure (combined, names <> more)
interpretPattern' (TypedSyntaxPattern spat stype) = do
    (pat, bindings) <- interpretPatternBindings spat
    typedPat <- builderLift $ do
        mtn <- interpretType @'Negative stype
        case mtn of
            MkSome tn -> do
                tpw <- qRunTypeResult $ invertType tn
                let
                    pc :: QPatternConstructor
                    pc =
                        toPatternConstructor (mkShimWit tn) (ConsListType tpw NilListType)
                            $ PureFunction
                            $ pure
                            $ \a -> (a, ())
                qConstructPattern pc [pat]
    return (typedPat, bindings)
interpretPattern' (DynamicTypedSyntaxPattern spat stype) = do
    (pat, bindings) <- interpretPatternBindings spat
    typedPat <- builderLift $ do
        mtn <- interpretType @'Negative stype
        case mtn of
            MkSome tn -> do
                mdtn <- getGreatestDynamicSupertype tn
                case mdtn of
                    MkShimWit dtn (MkPolarShim (MkPolyComposeShim dtconvexpr)) -> do
                        tpw <- qRunTypeResult $ invertType tn
                        let
                            pc :: QPatternConstructor
                            pc =
                                toPatternConstructor (mkShimWit dtn) (ConsListType tpw NilListType)
                                    $ ImpureFunction
                                    $ fmap (\conv -> fmap (\a -> (a, ())) . shimToFunction conv) dtconvexpr
                        qConstructPattern pc [pat]
    return (typedPat, bindings)
interpretPattern' (NamespaceSyntaxPattern spat nsref) = do
    outerScope <- refGet scopeRef
    (MkSealedPattern ptype (MkPattern wits match), bindings) <- interpretPatternBindings spat
    refPut scopeRef outerScope
    renamed <- for bindings $ \(MkPatternBinding vid ns name) -> do
        let
            name' = namespaceConcat nsref name
            fullName = namespaceConcatFullName ns name'
            vid' = case vid of
                LambdaVarID number _ -> LambdaVarID number fullName
                _ -> vid
        registerVariable fullName vid'
        return (vid, MkPatternBinding vid' ns name')
    let
        renameWitness (MkSomeFor (MkNameWitness vid wit) project) =
            let
                vid' = case lookup vid renamed of
                    Just (MkPatternBinding newID _ _) -> newID
                    Nothing -> vid
                in MkSomeFor (MkNameWitness vid' wit) project
    return (MkSealedPattern ptype (MkPattern (fmap renameWitness wits) match), fmap snd renamed)
interpretPattern' (LetSyntaxPattern spat bindings) = do
    pat <- interpretPatternBindings spat
    foldM addBinding pat bindings
    where
        addBinding (pat, names) (MkSyntaxBinding bindPat bindExpr) = do
            expr <- builderLift $ interpretExpression bindExpr
            (nextPat, nextNames) <- interpretPatternBindings bindPat
            combined <- builderLift $ do
                match <- qExpressionPatternMatch expr nextPat
                qPatternThenMatch pat match
            return (combined, names <> nextNames)
interpretPattern' (DebugSyntaxPattern t spat) = do
    (pat, bindings) <- interpretPatternBindings spat
    liftIO $ debugMessage $ t <> ": " <> pack (show pat)
    return (pat, bindings)

interpretPattern :: SyntaxPattern -> QScopeBuilder QPattern
interpretPattern = fmap fst . interpretPatternBindings

interpretPatternBindings :: SyntaxPattern -> QScopeBuilder InterpretedPattern
interpretPatternBindings (MkWithSourcePos spos pat) = do
    scopeSetSourcePos spos
    interpretPattern' pat

interpretExpression :: SyntaxExpression -> QInterpreter QExpression
interpretExpression (MkWithSourcePos spos sexpr) = paramWith sourcePosParam spos $ interpretExpression' sexpr

getRecordFields :: QInterpreter RecordFields
getRecordFields = do
    bindings <- fmap scopeBindings $ paramAsk scopeParam
    return $ \name -> do
        (_, item) <- bindingMapLookupInfo bindings name
        return $ case siItem item of
            RecordConstructorItem rc -> recordValueFields $ recordConstructorToValue rc
            RecordValueItem rv -> recordValueFields rv
            _ -> []

recordValueFields :: QRecordValue -> [(Name, Bool)]
recordValueFields (MkQRecordValue sigs _) =
    listTypeToList (\(ValueSignature _ name _ def) -> (name, isJust def)) sigs

recordConstructorFields :: QRecordConstructor -> [Name]
recordConstructorFields (MkQRecordConstructor sigs _ _ _) =
    listVTypeToList (\(ValueSignature _ name _ _) -> name) sigs

data SingleBinding = MkSingleBinding
    { sbName :: FullName
    , sbVarID :: VarID
    , sbType :: Maybe SyntaxType
    , sbBody :: SyntaxExpression
    , sbRefVars :: RecordFields -> [FullName]
    , sbDoc :: RawMarkdown
    }

-- isRecursive flag is to fix issue #199
buildSingleBinding ::
    Maybe (FullName, Bool) ->
    Maybe SyntaxType ->
    SyntaxExpression ->
    RawMarkdown ->
    QScopeBuilder (FullName, SingleBinding)
buildSingleBinding mname sbType sbBody sbDoc = do
    (sbName, sbVarID) <-
        case mname of
            Nothing -> allocateLambdaVar Nothing
            Just (name, True) -> allocateLambdaVar $ Just name
            Just (name, False) -> do
                (_, varID) <- allocateLambdaVar Nothing
                return (name, varID)
    let sbRefVars = syntaxExpressionFreeVariables sbBody
    return (sbName, MkSingleBinding{..})

-- Store the match as one product before publishing any of its bindings.
buildPatternBindings ::
    RecordFields -> Bool -> SyntaxPattern -> FullName -> RawMarkdown -> QScopeBuilder [SingleBinding]
buildPatternBindings fields isRecursive spat@(MkWithSourcePos spos _) inputName doc = do
    names <- builderLift $ fmap nub $ syntaxPatternBindingVariables getFields spat
    let
        var name = MkWithSourcePos spos $ SEVar RootNamespace (fullNameRef name) Nothing
        pair = seConst spos $ SCConstructor SLPair
        unit = seConst spos $ SCConstructor SLUnit
        values = foldr (\name rest -> seApplys spos pair [var name, rest]) unit names
        matchExpr = seApply spos (seAbstract spos spat values) (var inputName)
        -- The output names are local to the match, including implicit record fields.
        matchRefs env = inputName : syntaxPatternFreeVariables spat env
    (matchName, matchBinding) <- buildSingleBinding Nothing Nothing matchExpr doc
    let
        anyPat = MkWithSourcePos spos AnySyntaxPattern
        pairPat pat1 pat2 = MkWithSourcePos spos $ ConstructorSyntaxPattern RootNamespace SLPair [pat1, pat2]
    projections <-
        for (zip [0 ..] names) $ \(fieldOffset, name) -> do
            let
                field = pairPat (MkWithSourcePos spos $ VarSyntaxPattern RootNamespace $ fullNameRef name) anyPat
                projection = foldr pairPat field (replicate fieldOffset anyPat :: [SyntaxPattern])
                expr = seApply spos (seAbstract spos projection $ var name) (var matchName)
            fmap snd $ buildSingleBinding (Just (name, isRecursive)) Nothing expr doc
    return $ matchBinding{sbRefVars = matchRefs} : projections
    where
        getFields ns ref = case lookupConstructorFields fields ns ref of
            Just sigs -> pure $ fmap fst sigs
            Nothing -> fmap (either (const []) recordConstructorFields) $ lookupPatternConstructor ref

typedSyntaxToSingleBindings ::
    RecordFields -> Bool -> SyntaxPattern -> Maybe SyntaxType -> SyntaxExpression -> RawMarkdown -> QScopeBuilder [SingleBinding]
typedSyntaxToSingleBindings fields isRecursive spat@(MkWithSourcePos _ pat) mstype sbody doc =
    case pat of
        VarSyntaxPattern ns name -> do
            (_, sb) <- buildSingleBinding (Just (namespaceConcatFullName ns name, isRecursive)) mstype sbody doc
            return $ pure sb
        _ -> do
            (pvname, sb) <- buildSingleBinding Nothing mstype sbody doc
            sbs <- buildPatternBindings fields isRecursive spat pvname doc
            return $ sb : sbs

syntaxToSingleBindings :: RecordFields -> Bool -> SyntaxBinding -> RawMarkdown -> QScopeBuilder [SingleBinding]
syntaxToSingleBindings fields isRecursive (MkSyntaxBinding (MkWithSourcePos _ (TypedSyntaxPattern spat stype)) sbody) doc =
    typedSyntaxToSingleBindings fields isRecursive spat (Just stype) sbody doc
syntaxToSingleBindings fields isRecursive (MkSyntaxBinding spat sbody) doc =
    typedSyntaxToSingleBindings fields isRecursive spat Nothing sbody doc

sbNode :: RecordFields -> SingleBinding -> (SingleBinding, FullName, [FullName])
sbNode fields sb = (sb, sbName sb, sbRefVars sb fields)

-- | Group bindings into a topologically-sorted list of strongly-connected components
clumpBindings :: RecordFields -> [SingleBinding] -> [[SingleBinding]]
clumpBindings fields sbb = fmap flattenSCC $ stronglyConnComp $ fmap (sbNode fields) sbb

mapVarID :: Map VarID (DefDoc, QExpression) -> [(FullName, VarID)] -> [(FullName, DefDoc, QExpression)]
mapVarID mm =
    mapMaybe $ \(n, v) -> do
        (d, e) <- lookup v mm
        return (n, d, e)

registerMapSingleBindings :: Map VarID (DefDoc, QExpression) -> [SingleBinding] -> QScopeBuilder ()
registerMapSingleBindings bmap sbinds = do
    let
        (internal, public) = partition (isInternalVarName . sbName) sbinds
        entries = mapVarID bmap . fmap (\sb -> (sbName sb, sbVarID sb))
        localItem (name, doc, expr) = (name, MkQScopeItem name doc $ ValueItem expr)
    registerLocalScope $ bindingInfosToScope $ fmap localItem $ entries internal
    registerLetBindingsDocs $ entries public

interpretRecursiveLetBindingsClump :: [SingleBinding] -> QScopeBuilder ()
interpretRecursiveLetBindingsClump sbinds = do
    bmap <-
        builderLift $ do
            bb <- for sbinds interpretBinding
            qUncheckedBindingsRecursiveLetExpr bb
    registerMapSingleBindings bmap sbinds

interpretRecursiveLetBindings :: [SingleBinding] -> QScopeBuilder ()
interpretRecursiveLetBindings sbinds = do
    case nonEmpty $ duplicates $ fmap sbName sbinds of
        Nothing -> return ()
        Just b -> throw $ InterpretBindingsDuplicateError b
    fields <- builderLift getRecordFields
    for_ (clumpBindings fields sbinds) interpretRecursiveLetBindingsClump

interpretSequentialLetBinding :: SingleBinding -> QScopeBuilder ()
interpretSequentialLetBinding sbind = do
    bmap <-
        builderLift $ do
            b <- interpretBinding sbind
            qBindingSequentialLetExpr b
    registerMapSingleBindings bmap $ pure sbind

interpretRecursiveDocDeclarations :: [SyntaxRecursiveDeclaration] -> QScopeBuilder ()
interpretRecursiveDocDeclarations ddecls = do
    outerFields <- builderLift getRecordFields
    let
        localFields = recordFieldsInRecursiveDeclarations ddecls outerFields
        interp ::
            SyntaxRecursiveDeclaration ->
            QScopeBuilder
                ( [(SourcePos, FullName, RawMarkdown, SyntaxRecursiveTypeDeclaration)]
                , QScopeBuilder ()
                , [SingleBinding]
                )
        interp (MkSyntaxWithDoc doc (MkWithSourcePos spos decl)) =
            case decl of
                TypeSyntaxDeclaration name defn -> return (pure (spos, name, doc, defn), mempty, mempty)
                SubtypeSyntaxDeclaration trustme sta stb mbody ->
                    return
                        (mempty, scopeSetSourcePos spos >> interpretSubtypeRelation trustme sta stb mbody doc, mempty)
                BindingSyntaxDeclaration sbind -> do
                    binds <- syntaxToSingleBindings localFields True sbind doc
                    return (mempty, mempty, binds)
    (typeDecls, subtypeSB, bindingDecls) <- fmap mconcat $ for ddecls interp
    let
        ?interpretExpression = interpretExpression
        in interpretRecursiveTypeDeclarations typeDecls
    subtypeSB
    interpretRecursiveLetBindings bindingDecls

interpretImportDeclaration :: ModuleName -> QInterpreter QDeclarations
interpretImportDeclaration modname = do
    newmod <- getModule modname
    return $ MkQDeclarations [moduleScope newmod] $ moduleDoc newmod

sectionHeading :: Text -> RawMarkdown -> QScopeBuilder --> QScopeBuilder
sectionHeading heading doc =
    prodCensor builderDocsProd $ \docs -> pureForest $ MkTree (MkDefDoc (HeadingDocItem $ plainText heading) doc) docs

allocateQRV :: SyntaxSignature -> QScopeBuilder (VarID, Some (QSignature 'Positive))
allocateQRV (MkSyntaxWithDoc _ (MkWithSourcePos _ (ValueSyntaxSignature name stype msdef))) = do
    curns <- builderLift $ paramAsk currentNamespaceParam
    (_, varid) <- allocatePolymorphicVar $ MkFullName name curns
    builderLift $ do
        sqtype <- interpretType @'Positive stype
        case sqtype of
            MkSome (qtype :: _ t) -> do
                mqdef <-
                    for msdef $ \sdef -> do
                        qdef <- interpretExpression sdef
                        qSubsumeExpressionToOpen qtype qdef
                return (varid, MkSome $ ValueSignature Nothing name qtype mqdef)
allocateQRV (MkSyntaxWithDoc _ (MkWithSourcePos _ (SupertypeConstructorSyntaxSignature{}))) =
    builderLift $ throw RecordFunctionSupertype

recordValueAddSig :: VarID -> Some (QSignature 'Positive) -> QRecordValue -> QInterpreter QRecordValue
recordValueAddSig varid (MkSome qsig@(ValueSignature _ _ qtype _)) (MkQRecordValue tt fexpr) = do
    fexpr' <- qPolyAbstractF varid (mkShimWit qtype) fexpr
    return $ MkQRecordValue (ConsListType qsig tt) fexpr'

subsumeRecordValue :: Some (QType 'Positive) -> QRecordValue -> QInterpreter QRecordValue
subsumeRecordValue qtype (MkQRecordValue sigs fexpr) = do
    fexpr' <- qSubsumeFExpr qtype fexpr
    return $ MkQRecordValue sigs fexpr'

interpretRecordValueDecl :: [SyntaxSignature] -> Maybe SyntaxType -> SyntaxExpression -> QInterpreter QRecordValue
interpretRecordValueDecl sigs mstype sexpr =
    withScopeBuilder (for sigs allocateQRV) $ \qrvsigs -> do
        expr <- interpretExpression sexpr
        let
            rv0 :: QRecordValue
            rv0 = MkQRecordValue NilListType $ toSealedFExpression expr
        rv <- unEndoM (concatmap (\(varid, qsig) -> MkEndoM $ recordValueAddSig varid qsig) qrvsigs) rv0
        case mstype of
            Nothing -> return rv
            Just stype -> do
                qtype <- interpretType @'Positive stype
                subsumeRecordValue qtype rv

interpretDeclaration :: SyntaxDeclaration -> QScopeBuilder ()
interpretDeclaration (MkSyntaxWithDoc doc (MkWithSourcePos spos decl)) = do
    scopeSetSourcePos spos
    case decl of
        DirectSyntaxDeclaration (TypeSyntaxDeclaration name defn) -> let
            ?interpretExpression = interpretExpression
            in interpretSequentialTypeDeclaration name doc defn
        DirectSyntaxDeclaration (SubtypeSyntaxDeclaration trustme sta stb mbody) -> do
            interpretSubtypeRelation trustme sta stb mbody doc
        DirectSyntaxDeclaration (BindingSyntaxDeclaration sbind) -> do
            binds <- syntaxToSingleBindings (const Nothing) False sbind doc
            for_ binds interpretSequentialLetBinding
        NonrecursiveTypeSyntaxDeclaration name defn -> let
            ?interpretExpression = interpretExpression
            in interpretNonrecursiveTypeDeclaration name doc defn
        RecordSyntaxDeclaration name sigs mtype expr -> do
            let
                docItem = valueDocItem name mtype
                docDescription = doc
            rv <- builderLift $ interpretRecordValueDecl sigs mtype expr
            registerRecordValue name MkDefDoc{..} rv
        DeclaratorSyntaxDeclaration declarator -> do
            sd <- builderLift $ interpretDeclarator declarator
            registerDeclarations sd
        DeclaratorInSyntaxDeclaration declarator declaration -> do
            sd <- builderLift $ interpretDeclaratorWith declarator $ runScopeBuilder $ interpretDeclaration declaration
            registerDeclarations sd
        ExposeDeclaration items -> do
            sd <- builderLift $ interpretExpose items
            outputDeclarations sd
        NamespaceSyntaxDeclaration makeSection nsn decls ->
            withCurrentNamespaceScope nsn
                $ ( if makeSection
                        then sectionHeading (showText nsn) doc
                        else id
                  )
                $ for_ decls interpretDeclaration
        DocSectionSyntaxDeclaration heading decls -> sectionHeading heading doc $ for_ decls interpretDeclaration
        SpliceSyntaxDeclaration sexpr -> do
            scope <-
                builderLift $ do
                    expr <- interpretExpression sexpr
                    spliceScope expr
            registerScope scope
        DebugSyntaxDeclaration nameref -> do
            mfd <- builderLift $ lookupDebugBindingInfo nameref
            liftIO
                $ debugMessage
                $ case mfd of
                    Just (fn, desc) -> showText nameref <> " = " <> showText fn <> ": " <> pack desc
                    Nothing -> showText nameref <> " not found"

interpretRecordArgList :: SyntaxRecordArgList -> QInterpreter (Bool, [(Name, QExpression)])
interpretRecordArgList (MkSyntaxRecordArgList wild sarglist) = do
    arglist <- for sarglist $ \(n, sv) -> do
        v <- interpretExpression sv
        return (n, v)
    return (wild, arglist)

interpretConstructor :: SyntaxConstructor -> QInterpreter QExpression
interpretConstructor (SLNumber n) =
    return
        $ case decode safeRationalNumber n of
            Just r ->
                case decode integerSafeRational r of
                    Just i ->
                        case decode naturalInteger i of
                            Just nat -> qConst nat
                            Nothing -> qConst i
                    Nothing -> qConst r
            Nothing -> qConst n
interpretConstructor (SLString v) = return $ qConst v
interpretConstructor (SLNamedConstructor v mvals) = do
    marglist <- for mvals interpretRecordArgList
    interpretValue v marglist
interpretConstructor SLPair = return $ qConst ((,) :: A -> B -> (A, B))
interpretConstructor SLUnit = return $ qConst ()

interpretConstant :: SyntaxConstant -> QInterpreter QExpression
interpretConstant SCIfThenElse = return $ qConst qifthenelse
interpretConstant (SCConstructor lit) = interpretConstructor lit

withMatch :: QMatch -> QInterpreter QPartialExpression -> QInterpreter QPartialExpression
withMatch match mexp =
    withScopeBuilder (registerMatchBindings match) $ \() -> do
        exp <- mexp
        qMatchGate match exp

withAllocateNewVar :: Maybe FullName -> (VarID -> QInterpreter a) -> QInterpreter a
withAllocateNewVar mn call = withScopeBuilder (allocateLambdaVar mn) $ \(_, varid) -> call varid

intepretLambdaMatch :: VarID -> SyntaxPattern -> QScopeBuilder QMatch
intepretLambdaMatch varid spat = do
    pat <- interpretPattern spat
    return $ qLambdaPatternMatch varid pat

interpretSinglePattern :: VarID -> SyntaxPattern -> QInterpreter QPartialExpression -> QInterpreter QPartialExpression
interpretSinglePattern varid spat mexp = withScopeBuilder (intepretLambdaMatch varid spat) $ \pat -> withMatch pat mexp

interpretCase :: VarID -> SyntaxCase -> QInterpreter QPartialExpression
interpretCase varid (MkSyntaxCase spat sbody) =
    interpretSinglePattern varid spat $ fmap sealedToPartialExpression $ interpretExpression sbody

specialCaseVarPatternsINTERNAL :: Bool
specialCaseVarPatternsINTERNAL = True

interpretMultiPattern ::
    FixedList n VarID ->
    FixedList n SyntaxPattern ->
    QInterpreter QPartialExpression ->
    QInterpreter QPartialExpression
interpretMultiPattern NilFixedList NilFixedList ma = ma
interpretMultiPattern (ConsFixedList v vv) (ConsFixedList spat spats) ma =
    interpretSinglePattern v spat $ interpretMultiPattern vv spats ma

interpretMulticase :: FixedList n VarID -> SyntaxMulticase n -> QInterpreter QPartialExpression
interpretMulticase varids (MkSyntaxMulticase spats sbody) =
    interpretMultiPattern varids spats $ fmap sealedToPartialExpression $ interpretExpression sbody

multiAbstractExpr :: FixedList n VarID -> QExpression -> QInterpreter QExpression
multiAbstractExpr NilFixedList exp = return exp
multiAbstractExpr (ConsFixedList v vv) exp = do
    exp' <- multiAbstractExpr vv exp
    qAbstractExpr v exp'

interpretNamespaceWith :: SyntaxNamespaceWith -> QInterpreter QScope
interpretNamespaceWith nswith@(MkSyntaxNamespaceWith sourcens _ destns) =
    getNamespaceWithScope sourcens destns $ syntaxNamespaceWithFilter nswith

partitionItem :: Namespace -> SyntaxNameRefItem -> ([Namespace], [FullNameRef])
partitionItem _ (NameSyntaxNameRefItem n) = ([], [n])
partitionItem curns (NamespaceSyntaxNameRefItem n) = ([namespaceConcatRef curns n], [])

interpretExpose :: [SyntaxNameRefItem] -> QInterpreter QDeclarations
interpretExpose items = do
    curns <- paramAsk currentNamespaceParam
    let (namespaces, names) = concatmap (partitionItem curns) items
    (scope, docs) <- exportScope namespaces names
    return $ MkQDeclarations{declsScopes = [scope], declsDocs = MkForest $ fmap pure docs}

interpretDeclarator :: SyntaxDeclarator -> QInterpreter QDeclarations
interpretDeclarator (SDLetSeq sdecls) = runScopeBuilder $ for_ sdecls interpretDeclaration
interpretDeclarator (SDLetRec sdecls) = runScopeBuilder $ interpretRecursiveDocDeclarations sdecls
interpretDeclarator (SDWith swns) = do
    scopes <- for swns interpretNamespaceWith
    return $ MkQDeclarations scopes mempty
interpretDeclarator (SDImport simps) = do
    scopedocs <- for simps $ \modname -> interpretImportDeclaration modname
    return $ mconcat scopedocs

interpretDeclaratorWith :: SyntaxDeclarator -> QInterpreter --> QInterpreter
interpretDeclaratorWith declarator ma = do
    sd <- interpretDeclarator declarator
    withDeclarations sd ma

interpretExpression' :: SyntaxExpression' -> QInterpreter QExpression
interpretExpression' (SESubsume sexpr stype) = do
    expr <- interpretExpression sexpr
    t <- interpretType stype
    qSubsumeExpr t expr
interpretExpression' (SEAbstract (MkSyntaxCase (MkWithSourcePos _ AnySyntaxPattern) sbody))
    | specialCaseVarPatternsINTERNAL =
        withAllocateNewVar Nothing $ \varid -> do
            expr <- interpretExpression sbody
            qAbstractExpr varid expr
interpretExpression' (SEAbstract (MkSyntaxCase (MkWithSourcePos _ (VarSyntaxPattern ns name)) sbody))
    | specialCaseVarPatternsINTERNAL =
        withAllocateNewVar (Just $ namespaceConcatFullName ns name) $ \varid -> do
            expr <- interpretExpression sbody
            qAbstractExpr varid expr
interpretExpression' (SEAbstract match) =
    withAllocateNewVar Nothing $ \varid -> do
        pexpr <- interpretCase varid match
        err <- getMissingCaseError
        qAbstractExpr varid $ partialToSealedExpression err pexpr
interpretExpression' (SEAbstracts (MkSome multimatch@(MkSyntaxMulticase spats _))) =
    withScopeBuilder (for spats $ \_ -> fmap snd $ allocateLambdaVar Nothing) $ \varids -> do
        pexpr <- interpretMulticase varids multimatch
        err <- getMissingCaseError
        multiAbstractExpr varids $ partialToSealedExpression err pexpr
interpretExpression' (SEDecl declarator sbody) = interpretDeclaratorWith declarator $ interpretExpression sbody
interpretExpression' (SEImply binds sbody) = do
    bexpr <- interpretExpression sbody
    substs <-
        for binds $ \(n, mtype, sexpr) -> do
            expr <- interpretExpression sexpr
            expr' <-
                case mtype of
                    Nothing -> return expr
                    Just stype -> do
                        t <- interpretType stype
                        qSubsumeExpr t expr
            return (n, expr')
    qImply substs bexpr
interpretExpression' (SEMatch scases) =
    withAllocateNewVar Nothing $ \varid -> do
        pexprs <- for scases $ interpretCase varid
        pexpr <- qPartialExpressionSumList pexprs
        err <- getMissingCaseError
        qAbstractExpr varid $ partialToSealedExpression err pexpr
interpretExpression' (SEMatches (MkSyntaxMulticaseList nn scases)) =
    withScopeBuilder (fixedListGenerate nn $ fmap snd $ allocateLambdaVar Nothing) $ \varids -> do
        pexprs <- for scases $ interpretMulticase varids
        pexpr <- qPartialExpressionSumList pexprs
        err <- getMissingCaseError
        multiAbstractExpr varids $ partialToSealedExpression err pexpr
interpretExpression' (SEApply sf sarg) = do
    f <- interpretExpression sf
    arg <- interpretExpression sarg
    qApplyExpr f arg
interpretExpression' (SEConst c) = interpretConstant c
interpretExpression' (SEVar _ name mvals) = do
    marglist <- for mvals interpretRecordArgList
    interpretValue name marglist
interpretExpression' (SEImplicitVar name) = return $ qVar $ ImplicitVarID name
interpretExpression' (SEAppQuote sexpr) = appNotationQuote $ interpretExpression sexpr
interpretExpression' (SEAppUnquote sexpr) = appNotationUnquote $ interpretExpression sexpr
interpretExpression' (SEList sexprs) = do
    exprs <- for sexprs interpretExpression
    qSequenceExpr exprs
interpretExpression' (SEDebug t sexpr) = do
    expr <- interpretExpression sexpr
    liftIO $ debugMessage $ t <> ": " <> pack (show expr)
    return expr
interpretExpression' (SESplice sexpr) = do
    expr <- interpretExpression sexpr
    spliceExpression expr
interpretExpression' (SEQuoteExpression sexpr) = return $ qConst $ fmap MkLangExpression $ interpretExpression sexpr
interpretExpression' (SEQuoteScope sdecls) = return $ qConst $ do
    decls <- interpretDeclarations sdecls
    declarationsToScope decls
interpretExpression' (SEQuoteType stype) = do
    t <- interpretNonpolarType stype
    return $ qConstValue $ mkLangTypeValue t
interpretExpression' (SEQuoteAnchor anchor) = return $ qConst anchor

spliceExpression :: QExpression -> QInterpreter QExpression
spliceExpression spliceexpr = do
    val <- qEvalExpr spliceexpr
    mexpr <- qUnifyValue @(QInterpreter LangExpression) val
    fmap unLangExpression mexpr

spliceScope :: QExpression -> QInterpreter QScope
spliceScope spliceexpr = do
    val <- qEvalExpr spliceexpr
    msd <- qUnifyValue @(QInterpreter QScope) val
    msd

checkExprVars :: QExpression -> QInterpreter ()
checkExprVars (MkSealedExpression _ expr) = do
    let
        getBadVarErrors ::
            forall t.
            NameWitness VarID (QShimWit 'Negative) t ->
            QInterpreter (Maybe (SourcePos, Some (NameWitness VarID (QShimWit 'Negative))))
        getBadVarErrors w@(MkNameWitness (BadVarID spos _) _) =
            paramWith sourcePosParam spos $ return $ Just $ (spos, MkSome w)
        getBadVarErrors _ = return Nothing
    errorMessages <- sequenceA $ freeWitnesses getBadVarErrors expr
    case nonEmpty $ catMaybes errorMessages of
        Nothing -> return ()
        Just ww@((spos, _) :| _) ->
            paramWith sourcePosParam spos $ do
                em <- mkErrorMessage
                throw $ em $ nameWitnessErrorType $ fmap snd ww

interpretClosedExpression :: SyntaxExpression -> QInterpreter QExpression
interpretClosedExpression sexpr = do
    expr <- interpretExpression sexpr
    checkExprVars expr
    return expr

interpretBinding :: SingleBinding -> QInterpreter QBinding
interpretBinding MkSingleBinding{..} = do
    let
        bdf fexpr = let
            docItem = valueDocItem sbName $ Just fexpr
            docDescription = sbDoc
            in MkDefDoc{..}
    mtype <- for sbType interpretType
    expr <- interpretClosedExpression sbBody
    return $ qBindExpr sbVarID bdf mtype expr

interpretDeclarationWith :: SyntaxDeclaration -> QInterpreter --> QInterpreter
interpretDeclarationWith sdecl ma = do
    sd <- runScopeBuilder $ interpretDeclaration sdecl
    withDeclarations sd ma

interpretGeneralSubtypeRelation ::
    TrustOrVerify -> SyntaxType -> SyntaxType -> SyntaxExpression -> QInterpreter QSubtypeConversionEntry
interpretGeneralSubtypeRelation trustme sta stb sbody = do
    ata <- interpretType @'Negative sta
    atb <- interpretType @'Positive stb
    case ata of
        MkSome ta@(dolanToMaybeType -> Just gta) ->
            case atb of
                MkSome tb@(dolanToMaybeType -> Just gtb) -> do
                    let
                        funcWit :: QIsoShimWit 'Positive _
                        funcWit = funcShimWit (mkShimWit ta) (mkShimWit tb)
                    body <- interpretExpression sbody
                    convexpr <- qSubsumeExpressionToOpenWit funcWit body
                    return
                        $ subtypeConversionEntry trustme Nothing gta gtb
                        $ fmap (functionToShim "user-subtype") convexpr
                _ -> throw $ InterpretTypeNotGroundedError $ exprShow atb
        _ -> throw $ InterpretTypeNotGroundedError $ exprShow ata

nonpolarSimpleEntityType :: QNonpolarType t -> QInterpreter (QGroundType '[] t, StorableGroundType t)
nonpolarSimpleEntityType (ToGroundedNonpolarType (MkNonpolarGroundedType t NilCCRArguments))
    | Just (NilListType, et) <- dolanToMonoGroundType t = return (t, et)
nonpolarSimpleEntityType t = throw $ InterpretTypeNotSimpleEntityError $ exprShow t

interpretIdentitySubtypeRelation :: SyntaxType -> SyntaxType -> QInterpreter QSubtypeConversionEntry
interpretIdentitySubtypeRelation sta stb = do
    ata <- interpretNonpolarType sta
    atb <- interpretNonpolarType stb
    case (ata, atb) of
        (MkSome ta, MkSome tb) -> do
            (gta, tea) <- nonpolarSimpleEntityType ta
            (gtb, _) <- nonpolarSimpleEntityType tb
            case getGroundFamily openEntityFamilyWitness gtb of
                Just (MkOpenEntityFamily oetb) ->
                    case oetb of
                        MkOpenEntityType _ _ SealedInstantiationPolicy -> throw $ InterpretOpenEntityTypeSealedError $ exprShow tb
                        _ -> do
                            adapterexpr <- storableGroundTypeAdapter tea NilArguments
                            return
                                $ case getGroundFamily openEntityFamilyWitness gta of
                                    Just (MkOpenEntityFamily _) ->
                                        MkSubtypeConversionEntry Verify gta gtb coerceSubtypeConversion
                                    Nothing ->
                                        MkSubtypeConversionEntry TrustMe gta gtb
                                            $ singleSubtypeConversion Nothing
                                            $ fmap
                                                ( \adapter ->
                                                    coerceShim "open entity"
                                                        . (functionToShim "entityConvert" $ storeAdapterConvert adapter)
                                                )
                                                adapterexpr
                Nothing -> throw $ InterpretTypeNotOpenEntityError $ exprShow tb

interpretSubtypeRelation ::
    TrustOrVerify -> SyntaxType -> SyntaxType -> Maybe SyntaxExpression -> RawMarkdown -> QScopeBuilder ()
interpretSubtypeRelation trustme sta stb mbody docDescription = do
    sce <-
        builderLift
            $ case mbody of
                Just body -> interpretGeneralSubtypeRelation trustme sta stb body
                Nothing -> interpretIdentitySubtypeRelation sta stb
    registerSubtypeConversion sce
    let
        diSubtype = exprShow sta
        diSupertype = exprShow stb
        docItem = SubtypeRelationDocItem{..}
    registerDocs $ pure MkDefDoc{..}

interpretDeclarations :: [SyntaxDeclaration] -> QInterpreter QDeclarations
interpretDeclarations sdecls = runScopeBuilder $ for_ sdecls interpretDeclaration

interpretModule :: SyntaxModule -> QInterpreter QModule
interpretModule (MkSyntaxModule sdecls) = do
    sdocs <- interpretDeclarations sdecls
    declarationsModule sdocs
