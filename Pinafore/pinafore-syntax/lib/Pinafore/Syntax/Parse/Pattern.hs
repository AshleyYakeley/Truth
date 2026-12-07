module Pinafore.Syntax.Parse.Pattern
    ( readPatterns
    , readPattern
    , readBinding
    )
where

import Shapes hiding (try)

import Pinafore.Syntax.Name
import Pinafore.Syntax.Parse.Basic
import Pinafore.Syntax.Parse.Constructor
import Pinafore.Syntax.Parse.Parser
import Pinafore.Syntax.Parse.Type
import Pinafore.Syntax.Syntax
import Pinafore.Syntax.Token

readPatterns :: Parser SyntaxExpression -> Parser [SyntaxPattern]
readPatterns expr = do
    ns <- readAskNamespace
    nspats <- many $ readPattern4 expr
    return $ fmap (\pat -> pat ns) nspats

nilPattern :: SyntaxPattern'
nilPattern =
    ConstructorSyntaxPattern RootNamespace (SLNamedConstructor (MkFullNameRef "[]" RootNamespaceRef) Nothing) []

consPattern :: SyntaxPattern -> SyntaxPattern -> SyntaxPattern'
consPattern pat1 pat2 =
    ConstructorSyntaxPattern
        RootNamespace
        (SLNamedConstructor (MkFullNameRef "::" RootNamespaceRef) Nothing)
        [pat1, pat2]

readWithSourcePos1 :: Parser (a -> t) -> Parser (a -> WithSourcePos t)
readWithSourcePos1 p = do
    MkWithSourcePos spos at <- readWithSourcePos p
    return $ \a -> MkWithSourcePos spos $ at a

modifyPattern1 :: (Namespace -> SyntaxPattern) -> Parser (Namespace -> SyntaxPattern)
modifyPattern1 patn =
    ( do
        readThis TokTypeJudge
        t <- readType
        readWithSourcePos1 $ return $ \ns -> TypedSyntaxPattern (patn ns) t
    )
        <|> ( do
                readThis TokTypeDynamic
                t <- readType
                readWithSourcePos1 $ return $ \ns -> DynamicTypedSyntaxPattern (patn ns) t
            )
        <|> ( do
                readThis TokAs
                nn <- readNamespaceRef
                readWithSourcePos1 $ return $ \ns -> NamespaceSyntaxPattern (patn ns) nn
            )

readPattern1 :: Parser SyntaxExpression -> Parser (Namespace -> SyntaxPattern)
readPattern1 expr = do
    pat <- readPattern2 expr
    chainModify modifyPattern1 pat

readPattern0 :: Parser SyntaxExpression -> Parser (Namespace -> SyntaxPattern)
readPattern0 expr = do
    pat <- readPattern1 expr
    chainModify
        ( \patn -> readWithSourcePos1 $ do
            readThis TokLet
            bindings <- readBraced $ readBindingInNamespace expr
            return $ \ns -> LetSyntaxPattern (patn ns) $ fmap ($ ns) bindings
        )
        pat

readPattern :: Parser SyntaxExpression -> Parser SyntaxPattern
readPattern expr = do
    ns <- readAskNamespace
    nspat <- readPattern0 expr
    return $ nspat ns

readBindingInNamespace :: Parser SyntaxExpression -> Parser (Namespace -> SyntaxBinding)
readBindingInNamespace expr = do
    pat <- readPattern0 expr
    readThis TokAssign
    defn <- expr
    return $ \ns -> MkSyntaxBinding (pat ns) defn

readBinding :: Parser SyntaxExpression -> Parser SyntaxBinding
readBinding expr = do
    ns <- readAskNamespace
    binding <- readBindingInNamespace expr
    return $ binding ns

readPattern2 :: Parser SyntaxExpression -> Parser (Namespace -> SyntaxPattern)
readPattern2 expr = do
    pat1n <- readPattern3 expr
    mpat2n <-
        optional $ do
            readExactlyThis TokOperator "::"
            readPattern2 expr
    case mpat2n of
        Nothing -> return pat1n
        Just pat2n -> readWithSourcePos1 $ return $ \ns -> consPattern (pat1n ns) (pat2n ns)

readPattern3 :: Parser SyntaxExpression -> Parser (Namespace -> SyntaxPattern)
readPattern3 expr =
    readWithSourcePos1
        ( try $ do
            c <- readConstructor Nothing
            args <- some $ readPattern4 expr
            return $ \ns -> ConstructorSyntaxPattern ns c $ fmap (\pat -> pat ns) args
        )
        <|> readPattern4 expr

readPattern4 :: Parser SyntaxExpression -> Parser (Namespace -> SyntaxPattern)
readPattern4 expr = do
    pat1 <- readPattern5 expr
    mpat2 <-
        optional $ do
            readThis TokAt
            readPattern4 expr
    case mpat2 of
        Nothing -> return pat1
        Just pat2 -> readWithSourcePos1 $ return $ \ns -> BothSyntaxPattern (pat1 ns) (pat2 ns)

listPattern :: [SyntaxPattern] -> SyntaxPattern'
listPattern [] = nilPattern
listPattern (p : pp) = consPattern p $ MkWithSourcePos (getSourcePos p) $ listPattern pp

readPattern5 :: Parser SyntaxExpression -> Parser (Namespace -> SyntaxPattern)
readPattern5 expr =
    readWithSourcePos1
        ( do
            readThis TokDebug
            text <- readThis TokString
            pat <- readPattern5 expr
            return $ \ns -> DebugSyntaxPattern text $ pat ns
        )
        <|> try
            ( readWithSourcePos1 $ do
                name <- readUFullNameRef
                (wild, entries) <- readRecordEntries $ do
                    pat <- readPattern0 expr
                    rhs <- optional $ readThis TokAssign >> expr
                    return $ \ns -> let
                        bp@(MkWithSourcePos spos _) = pat ns
                        in case rhs of
                            Just e -> pure $ MkSyntaxBinding bp e
                            Nothing -> case bp of
                                MkWithSourcePos _ (VarSyntaxPattern _ ref@(UnqualifiedFullNameRef _)) ->
                                    pure $ MkSyntaxBinding bp $ MkWithSourcePos spos $ SEVar ns ref Nothing
                                _ -> Nothing
                ns <- readAskNamespace
                bindings <- maybe (fail "expected a member name or pattern = expression") pure $ traverse ($ ns) entries
                return $ \dest -> RecordSyntaxPattern dest name wild bindings
            )
        <|> readWithSourcePos1
            ( do
                c <- readConstructor Nothing
                return $ \ns -> ConstructorSyntaxPattern ns c []
            )
        <|> readWithSourcePos1
            ( do
                nameRef <- readLFullNameRef
                return $ \ns -> VarSyntaxPattern ns nameRef
            )
        <|> readWithSourcePos1
            ( do
                readThis TokUnderscore
                return $ \_ -> AnySyntaxPattern
            )
        <|> ( do
                pats <- readBracket $ readCommaList $ readPattern0 expr
                readWithSourcePos1 $ return $ \ns -> listPattern $ fmap (\pat -> pat ns) pats
            )
        <|> readParen
            ( readWithSourcePos1
                ( do
                    tnames <- readThis TokOperator
                    return $ \ns -> VarSyntaxPattern ns $ tokenNamesToFullNameRef tnames
                )
                <|> ( do
                        spos <- getPosition
                        mpat1 <- optional $ readPattern0 expr
                        case mpat1 of
                            Nothing -> readWithSourcePos1 $ return $ \_ -> ConstructorSyntaxPattern RootNamespace SLUnit []
                            Just pat1 -> do
                                lpat2 <-
                                    many $ do
                                        readThis TokComma
                                        readPattern0 expr
                                return
                                    $ case lpat2 of
                                        [] -> pat1
                                        pat2 : patr -> let
                                            appair :: SyntaxPattern -> SyntaxPattern -> SyntaxPattern
                                            appair p1 p2 =
                                                MkWithSourcePos spos $ ConstructorSyntaxPattern RootNamespace SLPair [p1, p2]
                                            aptuple :: SyntaxPattern -> SyntaxPattern -> [SyntaxPattern] -> SyntaxPattern
                                            aptuple p1 p2 [] = appair p1 p2
                                            aptuple p1 p2 (p3 : pr) = appair p1 $ aptuple p2 p3 pr
                                            in \ns -> aptuple (pat1 ns) (pat2 ns) $ fmap (\pat -> pat ns) patr
                    )
            )
        <?> "pattern"
