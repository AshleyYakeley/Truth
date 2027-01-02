module Pinafore.Syntax.Parse.Expression
    ( readExpression
    , readModule
    , operatorFixity
    , applyOperatorPrecText
    , DoLine (..)
    , readDoLine
    )
where

import Language.Expression.Dolan
import Pinafore.Base
import Shapes hiding (try)

import Pinafore.Syntax.Name
import Pinafore.Syntax.Parse.Basic
import Pinafore.Syntax.Parse.Constructor
import Pinafore.Syntax.Parse.Error
import Pinafore.Syntax.Parse.Infix
import Pinafore.Syntax.Parse.Parser
import Pinafore.Syntax.Parse.Pattern
import Pinafore.Syntax.Parse.Type
import Pinafore.Syntax.Syntax
import Pinafore.Syntax.Token

readThisModifier :: Text -> Parser ()
readThisModifier t = readExactlyThis TokNamesLower $ let
    tnAbsolute = False
    tnName = MkName t
    tnSpace = []
    in MkTokenNames{..}

readStorableModifier :: Parser ()
readStorableModifier = readThisModifier "storable"

readTrustMeModifier :: Parser ()
readTrustMeModifier = readThisModifier "trustme"

readAbstractModifier :: Parser ()
readAbstractModifier = readThisModifier "abstract"

readSealedModifier :: Parser ()
readSealedModifier = readThisModifier "sealed"

withTypeCompanionNamespace :: FullName -> Parser --> Parser
withTypeCompanionNamespace name parser =
    case fnCompanion name of
        Just ns -> readWithNamespace ns parser
        Nothing -> fail "internal type name has no companion namespace"

readInstantiationPolicy :: Parser InstantiationPolicy
readInstantiationPolicy = do
    ia <- optional $ (readAbstractModifier $> AbstractInstantiationPolicy) <|> (readSealedModifier $> SealedInstantiationPolicy)
    return $ fromMaybe OpenInstantiationPolicy ia

readOpenEntityTypeDeclaration :: Parser SyntaxRecursiveDeclaration'
readOpenEntityTypeDeclaration = do
    readThis TokEntityType
    ia <- readInstantiationPolicy
    name <- readNewTypeFullName
    return $ TypeSyntaxDeclaration name $ OpenEntitySyntaxRecursiveTypeDeclaration ia

readEquivalentTypeDeclaration :: Parser SyntaxDeclaration'
readEquivalentTypeDeclaration = do
    readThis TokType
    storable <- optionalIs readStorableModifier
    name <- readNewTypeFullName
    parameters <- many readTypeParameter
    readThis TokAssign
    st <- readType
    return
        $ NonrecursiveTypeSyntaxDeclaration name
        $ EquivalentSyntaxNonrecursiveTypeDeclaration storable parameters st

readPredicateTypeDeclaration :: Parser SyntaxDeclaration'
readPredicateTypeDeclaration = do
    readThis TokPredicateType
    storable <- optionalIs readStorableModifier
    name <- readNewTypeFullName
    readThis TokSubtypeOf
    st <- readType
    readThis TokAssign
    predicate <- readExpression
    return
        $ NonrecursiveTypeSyntaxDeclaration name
        $ PredicateSyntaxNonrecursiveTypeDeclaration storable st predicate

readSubtypeDeclaration :: Parser SyntaxRecursiveDeclaration'
readSubtypeDeclaration = do
    readThis TokSubtype
    trustme <-
        fmap
            ( \case
                True -> TrustMe
                False -> Verify
            )
            $ optionalIs readTrustMeModifier
    sta <- readType
    readThis TokSubtypeOf
    stb <- readType
    mbody <-
        optional $ do
            readThis TokAssign
            readExpression
    return $ SubtypeSyntaxDeclaration trustme sta stb mbody

readSignature :: Parser SyntaxSignature
readSignature =
    readWithDoc
        $ readWithSourcePos
        $ ( do
                name <- readLName
                readThis TokTypeJudge
                t <- readType
                mdefv <-
                    optional $ do
                        readThis TokAssign
                        readExpression
                return $ ValueSyntaxSignature name t mdefv
          )
        <|> ( do
                name <- readUFullNameRef
                return $ SupertypeConstructorSyntaxSignature name
            )

readPlainDataTypeConstructor :: Parser SyntaxPlainDatatypeConstructorOrSubtype
readPlainDataTypeConstructor =
    ( do
        readThis TokSubtype
        readThis TokDataType
        name <- readNewTypeFullName
        constructors <- withTypeCompanionNamespace name $ readBraced $ readWithDoc readPlainDataTypeConstructor
        return $ SubtypeSyntaxConstructorOrSubtype name constructors
    )
        <|> ( do
                consName <- readNewUFullName
                fmap (ConstructorSyntaxConstructorOrSubtype consName)
                    $ ( do
                            sigs <- readBraced readSignature
                            return $ RecordSyntaxConstructor sigs
                      )
                    <|> ( do
                            mtypes <- many readType3
                            return $ PlainSyntaxConstructor mtypes ()
                        )
            )

readStorableDataTypeConstructor :: Parser SyntaxStorableDatatypeConstructorOrSubtype
readStorableDataTypeConstructor =
    ( do
        readThis TokSubtype
        readThis TokDataType
        readStorableModifier
        name <- readNewTypeFullName
        constructors <- withTypeCompanionNamespace name $ readBraced $ readWithDoc readStorableDataTypeConstructor
        return $ SubtypeSyntaxConstructorOrSubtype name constructors
    )
        <|> ( do
                consName <- readNewUFullName
                mtypes <- many readType3
                anchor <- readThis TokAnchor
                return $ ConstructorSyntaxConstructorOrSubtype consName $ PlainSyntaxConstructor mtypes anchor
            )

readPositiveParameter :: Parser Name
readPositiveParameter = do
    readExactlyThis TokOperator "+"
    readTypeVar

readNegativeParameter :: Parser Name
readNegativeParameter = do
    readExactlyThis TokOperator "-"
    readTypeVar

readTypeParameter :: Parser SyntaxTypeParameter
readTypeParameter =
    fmap PositiveSyntaxTypeParameter readPositiveParameter
        <|> fmap NegativeSyntaxTypeParameter readNegativeParameter
        <|> ( readParen
                $ ( do
                        varp <- readNegativeParameter
                        readThis TokComma
                        varq <- readPositiveParameter
                        return $ RangeSyntaxTypeParameter varp varq
                  )
                <|> ( do
                        varq <- readPositiveParameter
                        readThis TokComma
                        varp <- readNegativeParameter
                        return $ RangeSyntaxTypeParameter varp varq
                    )
            )
        <|> fmap DoubleRangeSyntaxTypeParameter readTypeVar

readDataTypeDeclaration :: Parser SyntaxRecursiveDeclaration'
readDataTypeDeclaration = do
    readThis TokDataType
    storable <- optionalIs readStorableModifier
    name <- readNewTypeFullName
    parameters <- many readTypeParameter
    msupertype <-
        optional $ do
            readThis TokSubtypeOf
            readType
    withTypeCompanionNamespace name
        $ case storable of
            True -> do
                case msupertype of
                    Nothing -> return ()
                    Just _ -> throw $ DeclareDatatypeStorableSupertypeError name
                constructors <- readBraced $ readWithDoc readStorableDataTypeConstructor
                return
                    $ TypeSyntaxDeclaration name
                    $ StorableDatatypeSyntaxRecursiveTypeDeclaration parameters constructors
            False -> do
                constructors <- readBraced $ readWithDoc readPlainDataTypeConstructor
                return
                    $ TypeSyntaxDeclaration name
                    $ PlainDatatypeSyntaxRecursiveTypeDeclaration parameters msupertype constructors

readTypeDeclaration :: Parser SyntaxRecursiveDeclaration'
readTypeDeclaration = choice [readOpenEntityTypeDeclaration, readSubtypeDeclaration, readDataTypeDeclaration]

readRecordDeclaration :: Parser SyntaxDeclaration'
readRecordDeclaration =
    try $ do
        ns <- readAskNamespace
        name <- readLName
        sigs <- readBraced readSignature
        mtype <-
            optional $ do
                readThis TokTypeJudge
                readType
        readThis TokAssign
        defn <- readExpression
        return $ RecordSyntaxDeclaration (MkFullName name ns) sigs mtype defn

readNamespaceWith :: Parser SyntaxNamespaceWith
readNamespaceWith = do
    ns <- readNamespace
    mnritems <-
        optional $ do
            neg <- optionalIs $ readThis TokExcept
            ritems <- readBrace $ readCommaList readNameRefItem
            return (not neg, ritems)
    masns <-
        optional $ do
            readThis TokAs
            readNamespace
    curns <- readAskNamespace
    return $ MkSyntaxNamespaceWith ns mnritems (fromMaybe curns masns)

readNamespaceDecl :: Parser SyntaxDeclaration'
readNamespaceDecl = do
    readThis TokNamespace
    sect <- optionalIs $ readThis TokDocSec
    curns <- readAskNamespace
    name <- readUName
    let ns = namespaceAppend [name] curns
    decls <- readWithNamespace ns $ readBraced readDeclaration
    return $ NamespaceSyntaxDeclaration sect ns decls

readDocSectionDecl :: Parser SyntaxDeclaration'
readDocSectionDecl = do
    readThis TokDocSec
    heading <- readThis TokString
    decls <- readBraced readDeclaration
    return $ DocSectionSyntaxDeclaration heading decls

readNameRefItem :: Parser SyntaxNameRefItem
readNameRefItem =
    ( do
        readThis TokNamespace
        name <- readNamespaceRef
        return $ NamespaceSyntaxNameRefItem name
    )
        <|> fmap NameSyntaxNameRefItem readFullNameRef

readDirectDeclaration :: Parser SyntaxRecursiveDeclaration'
readDirectDeclaration = readTypeDeclaration <|> fmap BindingSyntaxDeclaration (readBinding readExpression)

readDeclaratorDeclaration :: Parser SyntaxDeclaration'
readDeclaratorDeclaration = do
    sdeclarator <- readDeclarator
    ( try $ do
            sdecl <- readDeclaration
            return $ DeclaratorInSyntaxDeclaration sdeclarator sdecl
        )
        <|> (return $ DeclaratorSyntaxDeclaration sdeclarator)

readExposeDeclaration :: Parser SyntaxDeclaration'
readExposeDeclaration = do
    readThis TokExpose
    items <- readCommaList readNameRefItem
    return $ ExposeDeclaration items

readDebugDeclaration :: Parser SyntaxDeclaration'
readDebugDeclaration = do
    readThis TokDebug
    name <- readFullNameRef
    return $ DebugSyntaxDeclaration name

readDeclaration :: Parser SyntaxDeclaration
readDeclaration =
    readWithDoc
        $ readWithSourcePos
        $ choice
            [ readDebugDeclaration
            , readExposeDeclaration
            , readDeclaratorDeclaration
            , readRecordDeclaration
            , fmap DirectSyntaxDeclaration readDirectDeclaration
            , readEquivalentTypeDeclaration
            , readPredicateTypeDeclaration
            , readNamespaceDecl
            , readDocSectionDecl
            , fmap SpliceSyntaxDeclaration readSplice
            ]

readSubsumedExpression :: SyntaxExpression -> Parser SyntaxExpression
readSubsumedExpression expr = do
    mt <-
        optional $ do
            spos <- getPosition
            readThis TokTypeJudge
            t <- readType
            return (spos, t)
    case mt of
        Nothing -> return expr
        Just (spos, t) -> readSubsumedExpression $ MkWithSourcePos spos $ SESubsume expr t

readMkVar :: FullNameRef -> Parser SyntaxExpression'
readMkVar nref = do
    curns <- readAskNamespace
    return $ SEVar curns nref Nothing

-- following Haskell
-- https://www.haskell.org/onlinereport/haskell2010/haskellch4.html#x10-820061
operatorFixity :: Name -> Fixity
operatorFixity "." = MkFixity AssocRight 1
operatorFixity "^" = MkFixity AssocRight 2
operatorFixity "**" = MkFixity AssocLeft 2
operatorFixity "++" = MkFixity AssocLeft 2
operatorFixity "*" = MkFixity AssocLeft 3
operatorFixity "/" = MkFixity AssocLeft 3
operatorFixity "<*>" = MkFixity AssocLeft 3
operatorFixity "<:*:>" = MkFixity AssocLeft 3
operatorFixity "!$" = MkFixity AssocRight 3
operatorFixity "!$%" = MkFixity AssocRight 3
operatorFixity "!$$" = MkFixity AssocRight 3
operatorFixity "!$$%" = MkFixity AssocRight 3
operatorFixity "!@" = MkFixity AssocRight 3
operatorFixity "!@%" = MkFixity AssocRight 3
operatorFixity "!@@" = MkFixity AssocRight 3
operatorFixity "+" = MkFixity AssocLeft 4
operatorFixity "-" = MkFixity AssocLeft 4
operatorFixity "??" = MkFixity AssocLeft 4
operatorFixity "<+>" = MkFixity AssocLeft 4
operatorFixity "<:+:>" = MkFixity AssocLeft 4
operatorFixity "::" = MkFixity AssocRight 5
operatorFixity "<>" = MkFixity AssocRight 5
operatorFixity "==" = MkFixity AssocNone 6
operatorFixity "/=" = MkFixity AssocNone 6
operatorFixity "~==" = MkFixity AssocNone 6
operatorFixity "~/=" = MkFixity AssocNone 6
operatorFixity "<=" = MkFixity AssocNone 6
operatorFixity "<" = MkFixity AssocNone 6
operatorFixity ">=" = MkFixity AssocNone 6
operatorFixity ">" = MkFixity AssocNone 6
operatorFixity "<&>" = MkFixity AssocLeft 7
operatorFixity "<:&:>" = MkFixity AssocLeft 7
operatorFixity "<:&>" = MkFixity AssocLeft 7
operatorFixity "<\\>" = MkFixity AssocLeft 7
operatorFixity "<:\\>" = MkFixity AssocLeft 7
operatorFixity "<^>" = MkFixity AssocLeft 7
operatorFixity "&&" = MkFixity AssocRight 7
operatorFixity "<|>" = MkFixity AssocLeft 8
operatorFixity "<:|:>" = MkFixity AssocLeft 8
operatorFixity "||" = MkFixity AssocRight 8
operatorFixity ":=" = MkFixity AssocNone 9
operatorFixity "+=" = MkFixity AssocNone 9
operatorFixity "-=" = MkFixity AssocNone 9
operatorFixity ">>=" = MkFixity AssocLeft 10
operatorFixity ">>" = MkFixity AssocLeft 10
operatorFixity ">-" = MkFixity AssocRight 10
operatorFixity "$" = MkFixity AssocRight 11
operatorFixity _ = MkFixity AssocLeft 1

applyOperatorPrecText :: PrecText Text -> Name -> PrecText Text -> PrecText Text
applyOperatorPrecText ta n tb = applyOpPrecText ta (toText $ exprShow n, operatorFixity n) tb

expressionFixityReader :: FixityReader SyntaxExpression
expressionFixityReader =
    MkFixityReader
        { efrReadInfix =
            do
                spos <- getPosition
                tnames <- readThis TokOperator
                let name = tokenNamesToFullNameRef tnames
                var <- readMkVar name
                return
                    ( name
                    , operatorFixity $ tnName tnames
                    , \e1 e2 -> seApplys spos (MkWithSourcePos spos var) [e1, e2]
                    )
        , efrMaxPrecedence = 11
        }

readExpression :: Parser SyntaxExpression
readExpression = do
    expr <- readInfixed expressionFixityReader readExpression1
    readSubsumedExpression expr

readModule :: Parser SyntaxModule
readModule = do
    sdecls <- readLines readDeclaration
    return $ MkSyntaxModule sdecls

data DoLine
    = ExpressionDoLine SyntaxExpression
    | DeclarationDoLine SyntaxDeclaration
    | BindDoLine
        SyntaxPattern
        SyntaxExpression

readEitherDeclExpr :: Parser (Either SyntaxDeclaration SyntaxExpression)
readEitherDeclExpr =
    ( try $ do
        declr <- readDeclarator
        de <- readEitherDeclExpr
        case de of
            Left decl ->
                fmap Left $ readWithDoc $ readWithSourcePos $ return $ DeclaratorInSyntaxDeclaration declr decl
            Right expr -> fmap Right $ readWithSourcePos $ return $ SEDecl declr expr
    )
        <|> ( try $ do
                decl <- readDeclaration
                return $ Left decl
            )
        <|> ( do
                expr <- readExpression
                return $ Right expr
            )

readDeclExprDoLine :: Parser DoLine
readDeclExprDoLine = do
    de <- readEitherDeclExpr
    return
        $ case de of
            Left decl -> DeclarationDoLine decl
            Right expr -> ExpressionDoLine expr

readBindDoLine :: Parser DoLine
readBindDoLine = do
    pat <-
        try $ do
            pat <- readPattern readExpression
            readThis TokBackMap
            return pat
    expr <- readExpression
    return $ BindDoLine pat expr

readDoLine :: Parser DoLine
readDoLine = readBindDoLine <|> readDeclExprDoLine

doLines :: DoLine -> [DoLine] -> Parser SyntaxExpression
doLines (ExpressionDoLine expr) [] = return expr
doLines _ [] = fail "last line of do block not expression"
doLines (ExpressionDoLine expra) (l : ll) = do
    exprb <- doLines l ll
    var <- readMkVar $ UnqualifiedFullNameRef ">>"
    return $ seApplys (getSourcePos expra) (MkWithSourcePos (getSourcePos exprb) var) [expra, exprb]
doLines (BindDoLine pat expra) (l : ll) = do
    exprb <- doLines l ll
    var <- readMkVar $ UnqualifiedFullNameRef ">>="
    return
        $ seApplys
            (getSourcePos expra)
            (MkWithSourcePos (getSourcePos exprb) var)
            [expra, seAbstract (getSourcePos pat) pat exprb]
doLines (DeclarationDoLine sdecl@(MkSyntaxWithDoc _ (MkWithSourcePos spos _))) (l : ll) = do
    exprb <- doLines l ll
    return $ MkWithSourcePos spos $ SEDecl (SDLetSeq [sdecl]) exprb

readMulticase :: Parser (Some SyntaxMulticase)
readMulticase = do
    patlist <- readCommaList $ readPattern readExpression
    readThis TokMap
    expr <- readExpression
    return $ fixedFromList patlist $ \_ pats -> MkSome $ MkSyntaxMulticase pats expr

getMulticase :: PeanoNatType n -> Some SyntaxMulticase -> Parser (SyntaxMulticase n)
getMulticase expected (MkSome mm) = let
    found = syntaxMulticaseLength mm
    in case testEquality expected found of
        Just Refl -> return mm
        Nothing ->
            throw
                $ MatchesDifferentCount (peanoToNatural $ witnessToValue expected) (peanoToNatural $ witnessToValue found)

withWithExpr :: Namespace -> [FullNameRef] -> Parser SyntaxExpression -> Parser SyntaxExpression'
withWithExpr ns names mexpr = do
    curns <- readAskNamespace
    expr <- mexpr
    return $ SEDecl (SDWith [MkSyntaxNamespaceWith ns (Just (True, fmap NameSyntaxNameRefItem names)) curns]) expr

readDeclarator :: Parser SyntaxDeclarator
readDeclarator =
    ( do
        readThis TokLet
        ( do
                readThis TokRec
                sdecls <- readBraced $ readWithDoc $ readWithSourcePos readDirectDeclaration
                return $ SDLetRec sdecls
            )
            <|> ( do
                    sdecls <- readBraced readDeclaration
                    return $ SDLetSeq sdecls
                )
    )
        <|> ( do
                readThis TokWith
                snws <- readCommaList readNamespaceWith
                return $ SDWith snws
            )
        <|> ( do
                readThis TokImport
                simps <- readCommaList readModuleName
                return $ SDImport simps
            )

readSplice :: Parser SyntaxExpression
readSplice = readBracketed TokSpliceOpenBrace TokCloseBrace readExpression

readExpression1 :: Parser SyntaxExpression
readExpression1 =
    readWithSourcePos
        ( do
            readThis TokFn
            ( do
                    multimatches <- readBraced readMulticase
                    case multimatches of
                        [] -> return $ SEMatch []
                        MkSome m : _ -> do
                            let n = syntaxMulticaseLength m
                            smm <- for multimatches $ getMulticase n
                            return $ SEMatches $ MkSyntaxMulticaseList n smm
                )
                <|> ( do
                        mmatch <- readMulticase
                        return $ SEAbstracts mmatch
                    )
        )
        <|> readWithSourcePos
            ( do
                readThis TokImply
                sdecls <-
                    readBraced $ do
                        name <- readThis TokImplicitName
                        mtype <-
                            optional $ do
                                readThis TokTypeJudge
                                readType
                        readThis TokAssign
                        defn <- readExpression
                        return (name, mtype, defn)
                sbody <- readExpression
                return $ SEImply sdecls sbody
            )
        <|> readWithSourcePos
            ( do
                sdecl <- readDeclarator
                sbody <- readExpression
                return $ SEDecl sdecl sbody
            )
        <|> readWithSourcePos
            ( do
                readThis TokDo
                mns <- optional readNamespaceQualifier
                let ns = fromMaybe "Action." mns
                withWithExpr ns ["map", "pure", "apply", "liftA2", "**", ">>", ">>="] $ do
                    dl <- readBraced readDoLine
                    case dl of
                        [] -> fail "empty 'do' block"
                        l : ll -> doLines l ll
            )
        <|> ( do
                spos <- getPosition
                readThis TokIf
                metest <- readExpression
                readThis TokThen
                methen <- readExpression
                readThis TokElse
                meelse <- readExpression
                return $ seApplys spos (seConst spos SCIfThenElse) [metest, methen, meelse]
            )
        <|> readWithSourcePos
            ( do
                readThis TokDebug
                text <- readThis TokString
                expr <- readExpression1
                return $ SEDebug text expr
            )
        <|> readExpression2

readExpression2 :: Parser SyntaxExpression
readExpression2 = do
    spos <- getPosition
    sfunc <- readExpression3
    sargs <- many readExpression3
    return $ seApplys spos sfunc sargs

readExpression3 :: Parser SyntaxExpression
readExpression3 =
    readWithSourcePos
        ( do
            name <- readThis TokImplicitName
            return $ SEImplicitVar name
        )
        <|> readWithSourcePos
            ( do
                name <- readLFullNameRef
                ( do
                        rv <- readRecordValue readExpression
                        curns <- readAskNamespace
                        return $ SEVar curns name $ Just rv
                    )
                    <|> (readMkVar name)
            )
        <|> readWithSourcePos
            ( do
                c <- readConstructor $ Just readExpression
                case c of
                    SLNamedConstructor ref args -> do
                        ns <- readAskNamespace
                        return $ SEVar ns ref args
                    _ -> return $ SEConst $ SCConstructor c
            )
        <|> readWithSourcePos
            ( do
                readThis TokAp
                mns <- optional readNamespaceQualifier
                let ns = fromMaybe "WholeModel." mns
                readBrace
                    $ withWithExpr ns ["map", "pure", "apply", "liftA2", "**", ">>"]
                    $ readWithSourcePos
                    $ do
                        rexpr <- readExpression
                        return $ SEAppQuote rexpr
            )
        <|> readWithSourcePos (fmap SESplice readSplice)
        <|> readWithSourcePos
            ( do
                sname <- readThis TokSpecialName
                case sname of
                    "expression" -> readBrace $ fmap SEQuoteExpression readExpression
                    "scope" -> readBrace $ fmap SEQuoteScope $ readLines readDeclaration
                    _ -> mzero
            )
        <|> readWithSourcePos
            ( do
                readThis TokAt
                t <- readType3
                return $ SEQuoteType t
            )
        <|> readWithSourcePos
            ( do
                anchor <- readThis TokAnchor
                return $ SEQuoteAnchor anchor
            )
        <|> readWithSourcePos
            ( do
                readThis TokUnquote
                rexpr <- readExpression3
                return $ SEAppUnquote rexpr
            )
        <|> ( readParen
                $ readWithSourcePos
                    ( do
                        tnames <- readThis TokOperator
                        readMkVar $ tokenNamesToFullNameRef tnames
                    )
                <|> ( do
                        spos <- getPosition
                        msexpr1 <- optional readExpression
                        case msexpr1 of
                            Nothing -> return $ seConst spos $ SCConstructor SLUnit
                            Just sexpr1 -> do
                                lsexpr2 <-
                                    many $ do
                                        readThis TokComma
                                        readExpression
                                return
                                    $ case lsexpr2 of
                                        [] -> sexpr1
                                        sexpr2 : sexprs -> let
                                            appair :: SyntaxExpression -> SyntaxExpression -> SyntaxExpression
                                            appair e1 e2 = seApplys spos (seConst spos $ SCConstructor SLPair) [e1, e2]
                                            aptuple :: SyntaxExpression -> SyntaxExpression -> [SyntaxExpression] -> SyntaxExpression
                                            aptuple e1 e2 [] = appair e1 e2
                                            aptuple e1 e2 (e3 : er) = appair e1 $ aptuple e2 e3 er
                                            in aptuple sexpr1 sexpr2 sexprs
                    )
            )
        <|> readWithSourcePos
            ( do
                sexprs <-
                    readBracketed TokOpenBracket TokCloseBracket
                        $ ( do
                                expr1 <- readExpression
                                exprs <-
                                    many $ do
                                        readThis TokComma
                                        readExpression
                                return $ expr1 : exprs
                          )
                        <|> return []
                return $ SEList sexprs
            )
        <?> "expression"
