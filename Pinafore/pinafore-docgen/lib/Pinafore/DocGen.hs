module Pinafore.DocGen
    ( generateCommonMarkDoc
    , generateJSONDoc
    )
where

import Data.Aeson qualified as JSON
import Data.Aeson.Text qualified as JSON
import Data.Aeson.Types qualified as JSON
import Pinafore.Base
import Pinafore.Documentation
import Shapes

isSubtypeRel :: Tree DefDoc -> Bool
isSubtypeRel (MkTree (MkDefDoc SubtypeRelationDocItem{} _) _) = True
isSubtypeRel _ = False

trimDocL :: Tree DefDoc -> Forest DefDoc
trimDocL (MkTree n children) =
    case (docItem n, trimDocChildren children) of
        (HeadingDocItem{}, children'@(MkForest tt))
            | all isSubtypeRel tt -> children'
        (_, children') -> pureForest $ MkTree n children'

trimDocChildren :: Forest DefDoc -> Forest DefDoc
trimDocChildren children = bindForest children trimDocL

trimDoc :: Tree DefDoc -> Tree DefDoc
trimDoc (MkTree n children) = MkTree n $ trimDocChildren children

fors_ :: Monad m => s -> [a] -> (s -> a -> m s) -> m ()
fors_ olds aa f =
    case aa of
        [] -> return ()
        a : ar -> do
            news <- f olds a
            fors_ news ar f

moduleTree :: LibraryContext -> ModuleName -> IO (Tree DefDoc)
moduleTree libraryContext modname = do
    let ?library = libraryContext
    docs <- getModuleDocs modname
    let
        headingTitle :: MarkdownText
        headingTitle =
            case modname of
                "pinafore" -> plainText "Built In"
                _ -> plainText $ "import \\\"" <> showText modname <> "\\\""
        tree = MkTree (MkDefDoc (HeadingDocItem headingTitle) "") docs
    return $ trimDoc $ deepMergeTree (eqMergeOn docItem) tree

generateCommonMarkDoc :: Handle -> LibraryContext -> ModuleName -> IO ()
generateCommonMarkDoc outh libraryContext modname = do
    tree <- moduleTree libraryContext modname
    let
        runDocTree :: Int -> Int -> Bool -> Tree DefDoc -> IO Bool
        runDocTree hlevel ilevel oldHeading (MkTree MkDefDoc{..} (MkForest children)) = do
            let
                putMarkdown :: Markdown -> IO ()
                putMarkdown m = hPutStr outh $ unpack $ toText m
                putIndentMarkdown :: Markdown -> IO ()
                putIndentMarkdown m = putMarkdown $ indentMarkdownN ilevel m
                mapFullNameRef :: FullNameRef -> FullName
                mapFullNameRef fn = namespaceConcatFullName RootNamespace fn
                toMarkdown :: NamedText -> MarkdownText
                toMarkdown = plainText . runRelativeNamedText [RootNamespace]
                showMarkdown ::
                    forall a.
                    ShowNamedText a =>
                    a ->
                    MarkdownText
                showMarkdown = toMarkdown . showNamedText
                trailing :: [NamedText] -> MarkdownText
                trailing pp = concatmap (\p -> " " <> toMarkdown p) pp
                putBindDoc :: MarkdownText -> IO ()
                putBindDoc m = putIndentMarkdown $ paragraphMarkdown $ codeMarkdown m
                showNames :: NonEmpty FullNameRef -> MarkdownText
                showNames names = intercalate ", " $ toList $ fmap (boldMarkdown . showMarkdown . mapFullNameRef) names
            let
                newHeading =
                    case docItem of
                        HeadingDocItem{} -> True
                        _ -> False
            when (oldHeading && not newHeading) $ putIndentMarkdown $ titleMarkdown hlevel "Other"
            case docItem of
                ValueDocItem{..} ->
                    putBindDoc $ let
                        name = showNames diNames
                        nameType = name <> " : " <> toMarkdown diType
                        in nameType
                ValueSignatureDocItem{..} ->
                    putBindDoc $ let
                        name = boldMarkdown $ showMarkdown diSigName
                        nameType = name <> " : " <> toMarkdown diType
                        in nameType
                            <> if diHasDefault
                                then " [optional]"
                                else ""
                SupertypeConstructorSignatureDocItem{..} -> putBindDoc $ boldMarkdown $ showMarkdown diName
                ValuePatternDocItem{..} ->
                    putBindDoc $ let
                        name = showNames diNames
                        nameType = name <> " : " <> toMarkdown diType
                        in nameType
                TypeDocItem{..} ->
                    putIndentMarkdown
                        $ paragraphMarkdown
                        $ let
                            name = showNames diNames
                            in ( codeMarkdown
                                    $ "type "
                                    <> mif diStorable "storable "
                                    <> case (fmap nameIsInfix $ fullNameRefToUnqualified $ head diNames, diParams) of
                                        (Just True, p1 : pr) ->
                                            toMarkdown (showNamedText p1) <> " " <> name <> trailing (fmap showNamedText pr)
                                        _ -> name <> trailing (fmap showNamedText diParams)
                                    <> case diEquivalentDefn of
                                        Nothing -> ""
                                        Just syn -> " = " <> toMarkdown syn
                               )
                                <> case diGDS of
                                    Just (_, gds) -> " (from " <> codeMarkdown (toMarkdown gds) <> ")"
                                    Nothing -> mempty
                SubtypeRelationDocItem{..} ->
                    putBindDoc $ "subtype " <> toMarkdown diSubtype <> " <: " <> toMarkdown diSupertype
                HeadingDocItem{..} -> putIndentMarkdown $ titleMarkdown hlevel diTitle
            if docDescription == ""
                then return ()
                else putIndentMarkdown $ indentMarkdown $ paragraphMarkdown $ rawMarkdown docDescription
            let
                (hlevel', ilevel') =
                    if newHeading
                        then (succ hlevel, ilevel)
                        else (hlevel, succ ilevel)
            fors_ False children $ runDocTree hlevel' ilevel'
            return newHeading
    _ <- runDocTree 1 0 False tree
    return ()

mergeJSONStrings :: [JSON.Value] -> [JSON.Value]
mergeJSONStrings = let
    merge (JSON.String a) (JSON.String b : rest) = JSON.String (a <> b) : rest
    merge part rest = part : rest
    in foldr merge []

-- Only full names become references. Keep namespaces in the surrounding literal.
namedParts :: NamedText -> [JSON.Value]
namedParts =
    mergeJSONStrings
        . runIncludedText
            ( pure . \case
                Left t -> JSON.String t
                Right (FullNameNTI fn) -> JSON.object ["ref" JSON..= showText (relativeFullName [RootNamespace] fn)]
                Right (NamespaceNTI ns) -> JSON.String $ showText $ relativeNamespace [RootNamespace] ns
            )

docJSON :: Tree DefDoc -> JSON.Value
docJSON (MkTree MkDefDoc{..} (MkForest children)) = let
    nameText :: FullNameRef -> Text
    nameText = showText . relativeFullName [RootNamespace] . namespaceConcatFullName RootNamespace
    named :: Text -> NonEmpty FullNameRef -> [JSON.Pair]
    named kind names = ["kind" JSON..= kind, "names" JSON..= fmap nameText (toList names)]
    fields :: [JSON.Pair]
    fields = case docItem of
        HeadingDocItem{..} -> ["kind" JSON..= ("heading" :: Text), "title" JSON..= toText diTitle]
        ValueDocItem{..} -> named "value" diNames <> ["type" JSON..= namedParts diType]
        ValuePatternDocItem{..} -> named "pattern" diNames <> ["type" JSON..= namedParts diType]
        ValueSignatureDocItem{..} ->
            [ "kind" JSON..= ("field" :: Text)
            , "names" JSON..= [showText diSigName]
            , "type" JSON..= namedParts diType
            , "optional" JSON..= diHasDefault
            ]
        SupertypeConstructorSignatureDocItem{..} -> named "constructor" (diName :| [])
        TypeDocItem{..} ->
            named "type" diNames
                <> [ "storable" JSON..= diStorable
                   , "infix" JSON..= (fmap nameIsInfix (fullNameRefToUnqualified $ head diNames) == Just True)
                   , "parameters" JSON..= fmap (namedParts . showNamedText) diParams
                   , "equivalent" JSON..= fmap namedParts diEquivalentDefn
                   , "from" JSON..= fmap (namedParts . snd) diGDS
                   ]
        SubtypeRelationDocItem{..} ->
            [ "kind" JSON..= ("subtype" :: Text)
            , "subtype" JSON..= namedParts diSubtype
            , "supertype" JSON..= namedParts diSupertype
            ]
    in JSON.object $ fields <> ["description" JSON..= toText docDescription, "children" JSON..= fmap docJSON children]

generateJSONDoc :: Handle -> LibraryContext -> ModuleName -> IO ()
generateJSONDoc outh libraryContext modname = do
    MkTree _ (MkForest children) <- moduleTree libraryContext modname
    let doc = JSON.object ["module" JSON..= showText modname, "items" JSON..= fmap docJSON children]
    hPutStr outh $ unpack $ JSON.encodeToLazyText doc
