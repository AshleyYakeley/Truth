module Pinafore.Language.Interpret.FreeVars
    ( RecordFields
    , recordFieldsInRecursiveDeclarations
    , lookupConstructorFields
    , syntaxExpressionFreeVariables
    , syntaxPatternFreeVariables
    , syntaxPatternBindingVariables
    , syntaxNamespaceWithFilter
    )
where

import Data.Function (flip)

import Import

-- Member name and whether the declaration supplies a default.
type RecordFields = FullName -> Maybe [(Name, Bool)]

-- | Actually a superset, some of these might not be free.
syntaxExpressionFreeVariables :: SyntaxExpression -> RecordFields -> [FullName]
syntaxExpressionFreeVariables expr fields = let ?recordFields = fields in toList $ syntaxFreeVariables expr

syntaxPatternFreeVariables :: SyntaxPattern -> RecordFields -> [FullName]
syntaxPatternFreeVariables pat fields = let ?recordFields = fields in toList $ syntaxFreeVariables pat

data BindingThing
    = VarBindingThing Namespace FullNameRef
    | ConsBindingThing
        Namespace
        FullNameRef
        NamespaceRef
    deriving stock Eq

qualifyBinding :: NamespaceRef -> BindingThing -> BindingThing
qualifyBinding nsref (VarBindingThing ns name) = VarBindingThing ns $ namespaceConcat nsref name
qualifyBinding nsref (ConsBindingThing ns constructor dest) = ConsBindingThing ns constructor $ namespaceConcat nsref dest

bindingNames :: RecordFields -> BindingThing -> [FullName]
bindingNames _ (VarBindingThing ns name) = [namespaceConcatFullName ns name]
bindingNames fields (ConsBindingThing ns ref dest) =
    fmap (\name -> MkFullName name $ namespaceConcatRef ns dest)
        $ fmap fst
        $ fromMaybe []
        $ lookupConstructorFields fields ns ref

lookupConstructorFields :: RecordFields -> Namespace -> FullNameRef -> Maybe [(Name, Bool)]
lookupConstructorFields fields ns ref =
    choice $ fmap (fields . flip namespaceConcatFullName ref) $ toList $ namespaceAncestry ns

patternBoundNames :: (SyntaxBindingVariables t, ?recordFields :: RecordFields) => t -> ListSet FullName
patternBoundNames = setFromList . concatmap (bindingNames ?recordFields) . toList . syntaxBindingVariables

-- Earlier patterns can bind names used by later patterns and by the body.
scopedPatternFreeVars ::
    (SyntaxFreeVariables t, SyntaxBindingVariables t, ?recordFields :: RecordFields) =>
    t -> ListSet FullName -> ListSet FullName
scopedPatternFreeVars pat rest = syntaxFreeVariables pat <> difference rest (patternBoundNames pat)

syntaxPatternBindingVariables :: Monad m => (Namespace -> FullNameRef -> m [Name]) -> SyntaxPattern -> m [FullName]
syntaxPatternBindingVariables getFields pat = fmap mconcat $ for (toList $ syntaxBindingVariables pat) $ \case
    VarBindingThing ns name -> return [namespaceConcatFullName ns name]
    ConsBindingThing ns ref dest -> fmap (fmap $ \name -> MkFullName name $ namespaceConcatRef ns dest) $ getFields ns ref

class SyntaxFreeVariables t where
    syntaxFreeVariables :: (?recordFields :: RecordFields) => t -> ListSet FullName

instance SyntaxFreeVariables t => SyntaxFreeVariables (Maybe t) where
    syntaxFreeVariables Nothing = mempty
    syntaxFreeVariables (Just t) = syntaxFreeVariables t

instance SyntaxFreeVariables t => SyntaxFreeVariables [t] where
    syntaxFreeVariables tt = concatmap syntaxFreeVariables tt

instance SyntaxFreeVariables t => SyntaxFreeVariables (NonEmpty t) where
    syntaxFreeVariables tt = syntaxFreeVariables $ toList tt

instance SyntaxFreeVariables t => SyntaxFreeVariables (FixedList n t) where
    syntaxFreeVariables tt = syntaxFreeVariables $ toList tt

instance SyntaxFreeVariables st => SyntaxFreeVariables (WithSourcePos st) where
    syntaxFreeVariables (MkWithSourcePos _ e) = syntaxFreeVariables e

instance SyntaxFreeVariables (Name, SyntaxExpression) where
    syntaxFreeVariables (_, expr) = syntaxFreeVariables expr

instance SyntaxFreeVariables SyntaxCase where
    syntaxFreeVariables (MkSyntaxCase pat expr) = scopedPatternFreeVars pat $ syntaxFreeVariables expr

instance SyntaxFreeVariables (SyntaxMulticase n) where
    syntaxFreeVariables (MkSyntaxMulticase pats expr) =
        foldr scopedPatternFreeVars (syntaxFreeVariables expr) $ toList pats

instance SyntaxFreeVariables (Some SyntaxMulticase) where
    syntaxFreeVariables (MkSome m) = syntaxFreeVariables m

instance SyntaxFreeVariables SyntaxMulticaseList where
    syntaxFreeVariables (MkSyntaxMulticaseList _ l) = syntaxFreeVariables l

instance SyntaxFreeVariables SyntaxDeclarator where
    syntaxFreeVariables decl = scopedDeclaratorFreeVars decl mempty

instance SyntaxFreeVariables SyntaxRecordArgList where
    syntaxFreeVariables (MkSyntaxRecordArgList _ mexprs) = syntaxFreeVariables $ fmap snd mexprs

instance SyntaxFreeVariables SyntaxConstructor where
    syntaxFreeVariables (SLNamedConstructor _ mexprs) = syntaxFreeVariables mexprs
    syntaxFreeVariables _ = mempty

instance SyntaxFreeVariables SyntaxConstant where
    syntaxFreeVariables SCIfThenElse = mempty
    syntaxFreeVariables (SCConstructor sc) = syntaxFreeVariables sc

instance SyntaxFreeVariables SyntaxExpression' where
    syntaxFreeVariables (SESubsume expr _) = syntaxFreeVariables expr
    syntaxFreeVariables (SEConst sc) = syntaxFreeVariables sc
    syntaxFreeVariables (SEImplicitVar _) = mempty
    syntaxFreeVariables (SEVar ns name mb) =
        let
            wildcardRefs = case mb of
                Just (MkSyntaxRecordArgList True args) ->
                    setFromList
                        [ candidate
                        | (field, False) <- fromMaybe [] $ lookupConstructorFields ?recordFields ns name
                        , notElem field (fmap fst args)
                        , candidate <- possibleFullNames ns $ UnqualifiedFullNameRef field
                        ]
                _ -> mempty
            in opoint (namespaceConcatFullName ns name) <> syntaxFreeVariables mb <> wildcardRefs
    syntaxFreeVariables (SEApply f arg) = union (syntaxFreeVariables f) (syntaxFreeVariables arg)
    syntaxFreeVariables (SEAbstract match) = syntaxFreeVariables match
    syntaxFreeVariables (SEAbstracts match) = syntaxFreeVariables match
    syntaxFreeVariables (SEMatch match) = syntaxFreeVariables match
    syntaxFreeVariables (SEMatches match) = syntaxFreeVariables match
    syntaxFreeVariables (SEAppQuote expr) = syntaxFreeVariables expr
    syntaxFreeVariables (SEAppUnquote expr) = syntaxFreeVariables expr
    syntaxFreeVariables (SEImply binds expr) =
        concatmap (\(_, _, e) -> syntaxFreeVariables e) binds <> syntaxFreeVariables expr
    syntaxFreeVariables (SEDecl decl expr) = scopedDeclaratorFreeVars decl $ syntaxFreeVariables expr
    syntaxFreeVariables (SEList exprs) = syntaxFreeVariables exprs
    syntaxFreeVariables (SESplice _) = mempty
    syntaxFreeVariables (SEQuoteExpression _) = mempty
    syntaxFreeVariables (SEQuoteScope _) = mempty
    syntaxFreeVariables (SEQuoteType _) = mempty
    syntaxFreeVariables (SEQuoteAnchor _) = mempty
    syntaxFreeVariables (SEDebug _ expr) = syntaxFreeVariables expr

instance SyntaxFreeVariables SyntaxBinding where
    syntaxFreeVariables (MkSyntaxBinding pat expr) = syntaxFreeVariables pat <> syntaxFreeVariables expr

instance SyntaxFreeVariables SyntaxPattern' where
    syntaxFreeVariables AnySyntaxPattern = mempty
    syntaxFreeVariables VarSyntaxPattern{} = mempty
    syntaxFreeVariables (BothSyntaxPattern pat1 pat2) = scopedPatternFreeVars pat1 $ syntaxFreeVariables pat2
    syntaxFreeVariables (ConstructorSyntaxPattern _ _ pats) = foldr scopedPatternFreeVars mempty pats
    syntaxFreeVariables (RecordSyntaxPattern ns ref _ entries) =
        let
            members = setFromList $ bindingNames ?recordFields $ ConsBindingThing ns ref CurrentNamespaceRef
            in concatmap (\(MkSyntaxBinding p e) -> syntaxFreeVariables p <> difference (syntaxFreeVariables e) members) entries
    syntaxFreeVariables (TypedSyntaxPattern pat _) = syntaxFreeVariables pat
    syntaxFreeVariables (DynamicTypedSyntaxPattern pat _) = syntaxFreeVariables pat
    syntaxFreeVariables (NamespaceSyntaxPattern pat _) = syntaxFreeVariables pat
    syntaxFreeVariables (LetSyntaxPattern pat bindings) = scopedPatternFreeVars pat $ foldr bindingFreeVars mempty bindings
        where
            bindingFreeVars (MkSyntaxBinding bindPat bindExpr) rest =
                syntaxFreeVariables bindExpr <> scopedPatternFreeVars bindPat rest
    syntaxFreeVariables (DebugSyntaxPattern _ pat) = syntaxFreeVariables pat

instance SyntaxFreeVariables t => SyntaxFreeVariables (SyntaxWithDoc t) where
    syntaxFreeVariables (MkSyntaxWithDoc _ decl) = syntaxFreeVariables decl

instance SyntaxFreeVariables SyntaxRecursiveDeclaration' where
    syntaxFreeVariables (BindingSyntaxDeclaration bind) = syntaxFreeVariables bind
    syntaxFreeVariables _ = mempty

instance SyntaxFreeVariables SyntaxDeclaration' where
    syntaxFreeVariables (DirectSyntaxDeclaration bind) = syntaxFreeVariables bind
    syntaxFreeVariables (NamespaceSyntaxDeclaration _ _ decls) = sequentialDeclarationFreeVars decls mempty
    syntaxFreeVariables (DocSectionSyntaxDeclaration _ decls) = sequentialDeclarationFreeVars decls mempty
    syntaxFreeVariables (DeclaratorSyntaxDeclaration decl) = syntaxFreeVariables decl
    syntaxFreeVariables (DeclaratorInSyntaxDeclaration decl subdecl) =
        scopedDeclaratorFreeVars decl $ syntaxFreeVariables subdecl
    syntaxFreeVariables _ = mempty

class SyntaxBindingVariables t where
    syntaxBindingVariables :: t -> ListSet BindingThing

instance SyntaxBindingVariables t => SyntaxBindingVariables [t] where
    syntaxBindingVariables tt = concatmap syntaxBindingVariables tt

instance SyntaxBindingVariables t => SyntaxBindingVariables (NonEmpty t) where
    syntaxBindingVariables tt = syntaxBindingVariables $ toList tt

instance SyntaxBindingVariables t => SyntaxBindingVariables (FixedList n t) where
    syntaxBindingVariables tt = syntaxBindingVariables $ toList tt

instance SyntaxBindingVariables st => SyntaxBindingVariables (WithSourcePos st) where
    syntaxBindingVariables (MkWithSourcePos _ pat) = syntaxBindingVariables pat

instance SyntaxBindingVariables FullName where
    syntaxBindingVariables fname = singletonSet $ VarBindingThing RootNamespace $ fullNameRef fname

instance SyntaxBindingVariables SyntaxPattern' where
    syntaxBindingVariables AnySyntaxPattern = mempty
    syntaxBindingVariables (VarSyntaxPattern ns name) = singletonSet $ VarBindingThing ns name
    syntaxBindingVariables (BothSyntaxPattern pat1 pat2) =
        union (syntaxBindingVariables pat1) (syntaxBindingVariables pat2)
    syntaxBindingVariables (ConstructorSyntaxPattern _ _ pats) = syntaxBindingVariables pats
    syntaxBindingVariables (RecordSyntaxPattern ns ref wild entries) =
        syntaxBindingVariables entries <> (if wild then singletonSet $ ConsBindingThing ns ref CurrentNamespaceRef else mempty)
    syntaxBindingVariables (TypedSyntaxPattern pat _) = syntaxBindingVariables pat
    syntaxBindingVariables (DynamicTypedSyntaxPattern pat _) = syntaxBindingVariables pat
    syntaxBindingVariables (NamespaceSyntaxPattern pat nsref) =
        setFromList $ fmap (qualifyBinding nsref) $ toList $ syntaxBindingVariables pat
    syntaxBindingVariables (LetSyntaxPattern pat bindings) = syntaxBindingVariables pat <> syntaxBindingVariables bindings
    syntaxBindingVariables (DebugSyntaxPattern _ pat) = syntaxBindingVariables pat

instance SyntaxBindingVariables t => SyntaxBindingVariables (SyntaxWithDoc t) where
    syntaxBindingVariables (MkSyntaxWithDoc _ decl) = syntaxBindingVariables decl

instance SyntaxBindingVariables SyntaxRecursiveDeclaration' where
    syntaxBindingVariables (BindingSyntaxDeclaration bind) = syntaxBindingVariables bind
    syntaxBindingVariables _ = mempty

instance SyntaxBindingVariables SyntaxDeclarator where
    syntaxBindingVariables (SDLetSeq sdecls) = syntaxBindingVariables sdecls
    syntaxBindingVariables (SDLetRec sdecls) = syntaxBindingVariables sdecls
    syntaxBindingVariables SDImport{} = mempty
    syntaxBindingVariables SDWith{} = mempty

instance SyntaxBindingVariables SyntaxDeclaration' where
    syntaxBindingVariables (DirectSyntaxDeclaration bind) = syntaxBindingVariables bind
    syntaxBindingVariables (RecordSyntaxDeclaration name _ _ _) = syntaxBindingVariables name
    syntaxBindingVariables (DeclaratorSyntaxDeclaration declarator) = syntaxBindingVariables declarator
    syntaxBindingVariables (DeclaratorInSyntaxDeclaration _ decl) = syntaxBindingVariables decl
    syntaxBindingVariables _ = mempty

instance SyntaxBindingVariables SyntaxBinding where
    syntaxBindingVariables (MkSyntaxBinding pat _) = syntaxBindingVariables pat

scopedDeclaratorFreeVars ::
    (?recordFields :: RecordFields) =>
    SyntaxDeclarator -> ((?recordFields :: RecordFields) => ListSet FullName) -> ListSet FullName
scopedDeclaratorFreeVars (SDLetSeq decls) body = sequentialDeclarationFreeVars decls body
scopedDeclaratorFreeVars decl body =
    let
        fields = recordFieldsAfterDeclarator decl ?recordFields
        in let
            ?recordFields = fields
            in case decl of
                SDLetRec decls -> difference (syntaxFreeVariables decls <> body) (patternBoundNames decls)
                _ -> body

sequentialDeclarationFreeVars ::
    (?recordFields :: RecordFields) =>
    [SyntaxDeclaration] -> ((?recordFields :: RecordFields) => ListSet FullName) -> ListSet FullName
sequentialDeclarationFreeVars [] body = body
sequentialDeclarationFreeVars (decl : decls) body =
    let
        refs = syntaxFreeVariables decl
        fields = recordFieldsAfterDeclaration decl ?recordFields
        in refs <> (let ?recordFields = fields in difference (sequentialDeclarationFreeVars decls body) (patternBoundNames decl))

recordFieldsAfterDeclarator :: SyntaxDeclarator -> RecordFields -> RecordFields
recordFieldsAfterDeclarator (SDLetSeq decls) fields = foldl' (flip recordFieldsAfterDeclaration) fields decls
recordFieldsAfterDeclarator (SDLetRec decls) fields = recordFieldsInRecursiveDeclarations decls fields
-- An import can add bindings without hiding the records already in scope.
recordFieldsAfterDeclarator SDImport{} fields = fields
recordFieldsAfterDeclarator (SDWith namespaces) fields = \name ->
    let
        findFields sw@(MkSyntaxNamespaceWith source _ dest) = do
            ref <- namespaceWithinFullNameRef dest name
            guard $ syntaxNamespaceWithFilter sw ref
            fields $ namespaceConcatFullName source ref
        in choice (fmap findFields $ reverse namespaces) <|> fields name

syntaxNamespaceWithFilter :: SyntaxNamespaceWith -> FullNameRef -> Bool
syntaxNamespaceWithFilter (MkSyntaxNamespaceWith source selection _) ref =
    case selection of
        Nothing -> True
        Just (include, items) -> any matches items == include
    where
        matches (NameSyntaxNameRefItem name) = ref == name
        matches (NamespaceSyntaxNameRefItem nsref) = isJust $ do
            refspace <- fnrSpace ref
            namespaceWithinRef (namespaceConcatRef source nsref) $ namespaceConcatRef source refspace

recordFieldsAfterDeclaration :: SyntaxDeclaration -> RecordFields -> RecordFields
recordFieldsAfterDeclaration (MkSyntaxWithDoc _ (MkWithSourcePos _ decl)) fields =
    case decl of
        RecordSyntaxDeclaration name sigs _ _ -> \ref -> if ref == name then Just (signatureFields sigs) else fields ref
        DirectSyntaxDeclaration subdecl -> recordFieldsAfterRecursiveDeclaration subdecl fields
        DeclaratorSyntaxDeclaration declarator -> recordFieldsAfterDeclarator declarator fields
        DeclaratorInSyntaxDeclaration _ subdecl -> recordFieldsAfterDeclaration subdecl fields
        NamespaceSyntaxDeclaration _ _ decls -> foldl' (flip recordFieldsAfterDeclaration) fields decls
        DocSectionSyntaxDeclaration _ decls -> foldl' (flip recordFieldsAfterDeclaration) fields decls
        SpliceSyntaxDeclaration{} -> const Nothing
        _ -> fields

recordFieldsInRecursiveDeclarations :: [SyntaxRecursiveDeclaration] -> RecordFields -> RecordFields
recordFieldsInRecursiveDeclarations decls =
    extendRecordFields $ concatmap (\(MkSyntaxWithDoc _ (MkWithSourcePos _ decl)) -> constructorSignatures decl) decls

recordFieldsAfterRecursiveDeclaration :: SyntaxRecursiveDeclaration' -> RecordFields -> RecordFields
recordFieldsAfterRecursiveDeclaration decl = extendRecordFields $ constructorSignatures decl

constructorSignatures :: SyntaxRecursiveDeclaration' -> [(FullName, (Namespace, [SyntaxSignature]))]
constructorSignatures (TypeSyntaxDeclaration name (PlainDatatypeSyntaxRecursiveTypeDeclaration _ _ constructors)) =
    collectConstructors (fromMaybe RootNamespace $ fnCompanion name) constructors
constructorSignatures (TypeSyntaxDeclaration name (StorableDatatypeSyntaxRecursiveTypeDeclaration _ constructors)) =
    collectConstructors (fromMaybe RootNamespace $ fnCompanion name) constructors
constructorSignatures _ = []

collectConstructors :: Namespace -> [SyntaxWithDoc (SyntaxConstructorOrSubtype extra)] -> [(FullName, (Namespace, [SyntaxSignature]))]
collectConstructors ns = concatmap $ \case
    MkSyntaxWithDoc _ (SubtypeSyntaxConstructorOrSubtype name constructors) ->
        collectConstructors (fromMaybe ns $ fnCompanion name) constructors
    MkSyntaxWithDoc _ (ConstructorSyntaxConstructorOrSubtype name constructor) ->
        [(name, (ns, signatures constructor))]
    where
        signatures (PlainSyntaxConstructor _ _) = []
        signatures (RecordSyntaxConstructor sigs) = sigs

extendRecordFields :: [(FullName, (Namespace, [SyntaxSignature]))] -> RecordFields -> RecordFields
extendRecordFields constructors outerFields = resolve []
    where
        ownConstructors :: Map FullName (Namespace, [SyntaxSignature])
        ownConstructors = mapFromList constructors
        resolve visited name
            | elem name visited = Nothing
            | otherwise = case lookup name ownConstructors of
                Nothing -> outerFields name
                Just (ns, sigs) -> Just $ let
                    own = signatureFields sigs
                    inherited = concatmap (inheritedFields (name : visited) ns) sigs
                    in own <> filter (\(field, _) -> notElem field $ fmap fst own) inherited
        inheritedFields visited ns (MkSyntaxWithDoc _ (MkWithSourcePos _ (SupertypeConstructorSyntaxSignature ref))) =
            fromMaybe [] $ lookupConstructorFields (resolve visited) ns ref
        inheritedFields _ _ _ = []

signatureFields :: [SyntaxSignature] -> [(Name, Bool)]
signatureFields = mapMaybe $ \case
    MkSyntaxWithDoc _ (MkWithSourcePos _ (ValueSyntaxSignature name _ def)) -> Just (name, isJust def)
    _ -> Nothing
